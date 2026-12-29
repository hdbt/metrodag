# metrodag (development version)

## Changes to figures

These changes alter some figures that 0.3.0 drew.

- `align` draws the main effect of a causal DAG as one straight line, in a
  drawing that is mostly about as large as without it. By default the arrow
  from exposure to outcome is treated like any other and mostly bends: of 30
  random DAGs with 8 to 12 variables, it is straight in three. With
  `align = c("X", "Y")` it is straight in all of them. They then have 329
  crossings instead of 310, and 19 of them are at most 10% larger, though one
  takes 2.7 times the area of the default drawing. In 0.3.0 aligned drawings
  skipped most refinements; without these, they have 377 crossings and take
  up to 3.9 times the area. Each refinement now runs and keeps the group in
  line, and a small drawing that has it in line anyway stays as it is without
  `align`. A character vector is now one group; 0.3.0 wanted it in a list.
  Drawings with repeated measures change too: the sixth gallery DAG has 10
  bends instead of 15. Components are packed as in other drawings unless a
  group has nodes in several of them. A layout with `align` takes about three
  times as long as one without in small DAGs, and up to twice as long in
  larger ones. This changes no drawing without `align`.
- Crowded DAGs have fewer arrow crossings. How well the variables of each
  rank can be ordered depends on the order that the search starts from, which
  was always that of their names. If this leaves at least three crossings, the
  search now also starts from five other fixed orders, and the best result is
  used if it saves at least three. Of 183 DAGs with 3 to 30 variables, 37 are
  drawn differently: 32 of them have fewer crossings, 4 as many and 1 two
  more. All 183 together have 1,663 crossings instead of 1,799. The changed
  drawings have as many bends as before, and 19 of them are smaller, but 18
  are larger, one of them 2.3 times. With labels, 17 instead of 9 of the 36
  changed drawings that have up to 20 variables export at 120 mm, and 31
  instead of 29 at 180 mm. A layout takes about as long as before. The gallery
  DAGs do not change, and neither do layouts with `ordering = "none"` or
  `sweeps = 0`.
- Layouts have fewer arrow crossings. A new last step, `uncross`, gives
  arrows that cross the cheapest route past all the others, without moving a
  station. Arrows that leave or enter the same station now rarely cross each
  other: a cause with eight effects had 11 crossings and now has none, and an
  exposure and outcome with three, four or five common causes had 2, 4 and 9
  and now have 1, 2 and 4. Some arrows bend more for it. Drawings without
  crossings do not change, and no station moves: of the six gallery DAGs,
  the fifth and the sixth lose one crossing each and the other four are
  drawn as before. A rerouted arrow can take the room of a label in a narrow
  figure: of the 20 labelled DAGs counted under `row_spacing` below, 8
  instead of 7 export at 85 mm by default, and 2 instead of 3 do so without
  a label problem, because in the fifth gallery DAG an arrow now lies
  between a label and its station. A drawing too large for the step's work
  budget is left as it is, and printing the layout says so. The step takes a
  fraction of a second for most DAGs, and several seconds for one of 36
  nodes and 60 arrows.
- Small drawings that run right or left have less blank space above and
  below. A drawing that spans fewer than four grid units from top to bottom,
  such as a chain or a triangle, had five units on both sides whatever its
  labels, so much of its export was blank. It now has the room that its
  labels, and a legend on its left or right, need: at least two units, as
  beside larger drawings, and at most five. With labels of up to two lines,
  exports of four DAGs with three to six variables are up to 22% shorter at
  85 mm, 13% to 36% at 120 mm and 31% to 43% at 180 mm. Figures whose labels
  need the room keep their height, and none of the 52 exports compared gained
  a label problem. On a page of a given height, as in a plot pane or a knitr
  chunk, the drawing is larger where five units did not fit and the same as
  before where they did. Of 108 exports with a given height, most of them too
  short for five units, 46 had drawing problems before and 26 have now; in
  one of these, a label newly lies on an arrow. Drawings that run down or up,
  and larger ones, do not change. To keep five units above and below, add
  `ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 5))`.
- A role legend too wide for its figure keeps more keys in a row. Above or
  below the drawing, it first breaks its longest labels onto two lines, then,
  with ggplot2 3.5.0 or later, draws its keys closer together, and only then
  moves keys to another row. At 85 mm a legend of six roles now takes two
  rows of three keys instead of six rows of one, so the figure is about
  20 mm shorter, and `metro_style(legend_columns = 2)` now gives two columns
  there.
- A legend in one column on the left or right that is wider than the
  drawing beside it wraps its labels at spaces to the width of that drawing,
  onto as many lines as they need, which leaves the drawing more room.
  Labels take more lines only while the legend stays on the page, at the
  height at which the figure is drawn or exported; ggplot2 centres the
  legend on the drawing, so a title or subtitle above the drawing leaves it
  less room. Some figures now export at widths that used to fail: the
  causal example with a five-key legend on the right exports at 85 mm. A
  legend that fits on one line is not wrapped, so at 90 to 95 mm that
  figure may still ask for 100 mm.
- Legend labels break only between words, unless a single word is wider
  than the room the page gives a label beside its key; such a word is
  broken so that the legend stays on the page. A node-group name too wide
  for its figure could be split inside a word, and beside a narrow drawing
  letter by letter, into a legend taller than the figure that exported
  without a warning. Where labels beside the drawing cannot take more lines
  without leaving the page, the legend stays wide, and a figure whose
  drawing it leaves too narrow fails its size checks.
- With `legend_position` `"left"` or `"right"`, a long group name in the
  shared legend of `compare_metro_dags()`, which is drawn below the panels,
  is wrapped at spaces to the width of the figure. Version 0.3.0 could
  split it and the other labels inside words, into a narrow column that made
  the figure taller or, with a longer name, stopped its export.
- The `"metro"` style no longer draws routes in the exposure's blue or the
  outcome's vermilion. Its palette is now bluish green, reddish purple, wine,
  black and dark green, without the role colours or their neighbours sky blue
  and orange. Adjusted and selected stations keep the outlines of their
  legend keys, as exposure and outcome stations do. Figures drawn with
  `style = "metro"` change colour; layouts do not.
- Labels that still collide after placement are tried in narrower blocks
  one at a time when narrowing them all together does not help, or leaves
  conflicts. A label that reads better on more lines was held back by
  others that read worse when narrowed with it: in the two-column
  comparison of gallery 01 at 120 mm with `label_size = 2.7`, "Smoking at
  baseline" stayed over its own station, and now lies beside it on three
  lines. At most eight more placements are tried per drawing. Over the six
  gallery examples at 85, 120 and 180 mm, alone and in comparisons, drawing
  takes about 5% longer in all, nearly all of it in gallery 06, where each
  drawing tries about four more placements, keeps none, and takes up to
  0.8 s longer. None of the committed figures changes.
- Label placement now judges whether a slot reads as another station's as
  the diagnostics do, from the middle of each station's outline rather than
  its outer edge. A slot beside the corner of a square (adjusted) station
  could pass placement and still be reported: in gallery 02 at most widths
  from 80 to 100 mm, and in its two-column comparison at 160 to 180 mm,
  "Household income" was reported as nearer another station. It now lies
  at its own station, as it already did at 90 mm and in the comparison's
  other panel, at most widths over the edge of the station, which is
  reported as a label over its own station. None of the committed figures
  changes.
- Layouts with `align` and the line colours of the `"metro"` style no longer
  depend on the session's collation locale. Both ordered node names in that
  locale, so with mixed-case or accented names a figure drawn under en_US or
  de_DE collation could differ from the same figure drawn under C collation,
  as in `R CMD check`. Both now use C-locale (radix) order like the rest of
  the layout, so figures drawn under C collation are unchanged and others can
  change.
- Node names are made the same way everywhere. Whole numbers below 2^53 that
  name nodes are written in full, so the node 100000 is named and labelled
  `"100000"` instead of `"1e+05"`, and `exposure = 1e5` selects it. Node
  names break layout ties, so a graph with such identifiers can be laid out
  differently; refer to these nodes as `"100000"` in `labels`, `rank`,
  `align`, `node_groups` and `edge_style` keys. Names are converted to UTF-8,
  so a name declared as latin1 is laid out as the same name in UTF-8.
- The "Observed, not adjusted" legend key appears only when a station is
  drawn as observed, in single plots and in comparisons; specifying an
  adjustment set used to add it to every legend. Such figures can be a legend
  row shorter, which lowers the automatic export height.
- Unobserved stations and the Unobserved legend key are dashed on the Windows
  GDI device too (`png()`, `tiff()` and related devices with their default
  `type = "windows"`, which knitr's `png` device and `ggsave()` without ragg
  use); it drew dashed circles solid. Dashed outlines are now 72-sided
  polygons on the same circle, so nothing moves, and SVG exports contain a
  `<polygon>` where they had a dashed `<circle>`.
- Figures drawn or saved with `on_error = "warn"` that leave out arrows, or
  draw stations overlapping or cut off, are marked in one corner, for example
  'Incomplete: 2 arrows not drawn (on_error = "warn")', so that a missing
  arrow cannot pass for "no direct effect". In a small preview the mark can
  cover part of the figure.
- Arrowheads are outlined at most at the figure's `line_width`. Arrows drawn
  wider, by `highlight_paths()` (twice the line width by default) or a wide
  `edge_style` width, had heads outlined at their own width and shafts drawn
  to the tip, so their tips were blunt and neighbouring heads merged. Such an
  arrow's shaft and casing now end at the base of a pointed head. Where there
  is room, the head is drawn longer, up to three times as long as the arrow
  is wide and at most about two and a half times as wide at its base (longer
  at a narrow `arrow_angle`, so that it covers the shaft): as far as the
  arrow's last straight stretch allows and the length it adds keeps 0.4 mm
  from other stations and meets no label and no other arrow's route or head.
  Its length does not depend on the order in which the arrows are drawn.
  Where even the head as drawn cannot cover the round end of the shaft, the
  shaft and its casing end flat at the head's base, square to the head; in a
  translucent colour, a darker half disc shows where that flat end joins the
  rest of the shaft. Routes, labels and every check keep the regular head, so
  the longer head moves no arrow and does not change whether a figure fits or
  what it reports. Highlighted figures report fewer overlapping heads. Arrows
  no wider than `line_width` are drawn as before.

## New features

- The new function `fit_metro_dag()` finds settings with which a finished
  figure fits a journal column, without changing its layout. It draws the
  figure as it is, then with wider rows (`row_spacing`), then with 7 pt labels
  (`label_size`), and only then with `codes`, each time as `save_metro_dag()`
  would export it. It returns the first version in which every arrow fits, no
  label meets anything else and no arrowheads overlap, and says which settings
  to copy into the call that draws the figure. A comparison is first drawn in
  fewer columns. Of 20 labelled DAGs at 85 mm, 2 have no such problem as drawn
  and 17 have none once fitted: 5 of these need wider rows, 4 need smaller
  labels too, and 6 need codes. The other 3 have too little room for their
  arrows at that width, so the function stops and names a width at which they
  fit: 105 mm for one and 115 mm for two. It has drawn them at that width,
  while the size in the error of an export is an estimate. A fit takes a few
  seconds for most DAGs, and up to about half a minute for one of 20
  variables.
- `compare_metro_dags()` also compares DAGs, not only analyses of one DAG. Give
  it a list, such as `list("No confounding" = dag1, "Confounding" = dag2)`, and
  it draws each DAG in a panel of its own, on one layout that they share. What
  the DAGs have in common, labels included, is at the same place in every panel,
  so only the variables and arrows in which they differ change. Drawn one by
  one, DAGs that differ by a single arrow rarely look alike: in 27 of 30 pairs
  with 5 to 7 variables, at most two variables were at the same place, even with
  `like`. Roles can be given for all the DAGs, as in `exposure = "X"`, or for
  single ones in `views`. Each panel is a plot of its own DAG, so
  `check_metro_adjustment()` and `highlight_paths()` work on it. DAGs that
  disagree on the direction of an effect cannot share a layout; the error names
  the arrows. Comparisons of one graph do not change.
- `metro_dag()` and `plot_metro_dag()` write text on arrows, such as path
  coefficients: `edge_labels = c("X->M" = "0.42")`, or a data frame with the
  columns `from`, `to` and `label`. It moves no station, arrow or label. The
  line of an arrow stops on both sides of its text; a sign such as `"+"`, and
  text that has too little room on the line, stands beside it. An arrow that
  the graph does not have is an error, as with `edge_style`, and so are
  numbers that are not given as text, since only you know how many digits to
  show. In `compare_metro_dags()`, each view can have its own text, such as the
  estimates of that analysis. Where a text has no place clear of other arrows,
  stations, labels and text, an export stops and names the arrow, and
  `diagnose_metro_dag()` reports the new type `edge_label_room`. A larger width,
  `row_spacing` or shorter text helps. In 14 DAGs with 4 to 17 arrows, a letter
  fits on every arrow from a width of 140 mm on, and a number such as -0.42 from
  180 mm on; at 120 mm they do in 11 and in 5 of them.
- `metro_dag()`, and every other function that takes a graph, also takes
  DAGitty model code as text: the code that dagitty.net shows, only its
  statements, such as `"C -> {X Y}; X -> Y"`, or the lines of a file read with
  `readLines()`. metrodag reads the code itself, so the dagitty package need
  not be installed, and the figure is the one drawn from the dagitty object.
  Exposure, outcome, adjusted, latent and selected variables get their roles;
  positions, labels and other attributes are ignored. A mistake in the code is
  an error that names its line and column and says how to put it right. So is
  code that DAGitty reads differently from what it seems to say, such as
  `lung-cancer` without quotes, which is two variables there. A role that
  DAGitty passes over, as in `X [Exposure]` or `X -> Y [outcome]`, gives a
  warning. Such text used to be refused with the advice to call
  `dagitty::dagitty()` first.
- `check_metro_adjustment()` says why an adjustment set fails; it used to print
  only `FALSE`. It names each adjusted variable that should not be in the set,
  as in "M lies on the causal path X -> M -> Y", and the biasing paths that the
  set leaves open, as in "X <- C -> Y", the shortest first. A path that
  adjusting for a collider opened names that variable, and a path that no valid
  adjustment can close says so. The result has the reasons as two data frames,
  `forbidden` and `open_paths`. The verdict still comes from dagitty, no other
  set is recommended, and a valid set prints as before. The paths are found
  without listing the closed ones, so they are named in dense graphs too.
- `highlight_paths()` shows every arrow on an open path in dense graphs too. It
  used to pick the paths from a list of all of them, closed ones included, that
  stopped at `limit` (10,000). In a graph of 24 variables and 101 arrows, this
  list held no open biasing path, so nothing was highlighted and a warning
  advised a larger `limit`. If there are more paths than `limit`, the function
  now searches for those of the chosen kind alone. In that graph it highlights
  the 66 arrows on open biasing paths, in a sixth of the time. The table of
  paths then has only that kind, the shortest first, and its attribute
  `truncated` says whether there are more. A warning appears only in the rare
  case that the search ends before it is certain of every arrow. Graphs with
  fewer paths give the same result as before.
- `metro_dag()`, `plot_metro_dag()` and `compare_metro_dags()` have a new
  argument `row_spacing`: the distance between the rows of the drawing,
  relative to the default of 1. A single-column figure often has too little
  room between its rows for labels. With `row_spacing = 1.5` its rows are
  1.5 times as far apart, so the figure is taller at the same width and its
  diagonals are steeper. Of 20 labelled DAGs at 85 mm, `save_metro_dag()`
  refuses 12 by default, 6 with `row_spacing = 1.5`, and 4 if the labels are
  also set in 7 pt type (`label_size = 2.5`). In the 7 that export at each
  of these settings, label problems fall from 14 to 8, and to 4 with 7 pt
  labels. In a drawing that runs down or up, a value below 1 makes a tall
  figure shorter. The layout and its metrics stay the same, and figures
  drawn without the argument do not change.
- `metro_dag()`, `layout_metro_dag()` and `compare_metro_dags()` have a new
  argument `like` for graphs that are still being edited. A layout and its
  mirror image are equally good, so adding or removing a single arrow could
  turn the whole drawing upside down. Give the earlier plot, comparison or
  layout as `like`, and the new drawing is mirrored if more pairs of its
  stations then lie in the order that they had. In 39 removals of one arrow
  from five DAGs, 22 turned round more than half of the pairs of stations
  that were not level; with `like` none does, and in the median removal every
  pair keeps its order. Crossings, bends and lengths are the same with and
  without `like`, and drawings made without it do not change.
- Drawing a graph again with other labels, roles or styles is quick. The 20
  layouts used last are kept in memory for the rest of the R session, and
  `metro_dag()`, `compare_metro_dags()` and `layout_metro_dag()` use them when
  the graph and the layout arguments are the same. For the third gallery DAG,
  `metro_dag()` took 25 s the first time and 0.1 s the second; printing and
  saving a figure take as long as before. A stored layout is identical to a
  newly computed one and gives the same warnings, and nothing is written to
  disk. Labels and roles in a node table or a DAGitty model are part of the
  graph, so changing them there computes the layout again; give those that
  you try out as arguments. `options(metrodag.layout_cache = FALSE)` switches
  this off and drops the stored layouts.
- `metro_style()` has a new argument `legend_title` that titles the role
  legend; `ggplot2::labs(shape = )` added to a plot does the same. The title
  is drawn above the keys with every supported version of ggplot2, and
  above or below the drawing it is wrapped to the drawing's width. From
  ggplot2 3.5.0 the plot's theme places it, with
  `legend.title.position = "top"`, so the titles of legends added to the
  plot go above their keys too. By default the legend has no title, as
  before, and `legend_title = ""` draws none either. So does
  `labs(shape = "")`, except in a plain patchwork composition, where ggplot2
  may draw it as a blank line above the keys; place such a plot with
  `patchwork::wrap_elements(full = as_metro_grob(p))`.

- `metro_dag()`, `plot_metro_dag()` and `compare_metro_dags()` have a new
  argument `codes`, which draws a short code at each station and gives the
  labels in a key below the drawing. It is for DAGs whose labels do not fit
  between their arrows in a narrow figure: of 20 labelled DAGs at 85 mm with
  `row_spacing = 1.5`, 17 export without a label problem with
  `codes = TRUE`, against 5 with their labels at the stations. The other 3
  have too little room for their arrows. `codes = TRUE` draws the node names
  if all have at most four characters, and numbers otherwise, or small
  letters where `node_groups` are marked with numbers. A vector named by
  node gives codes of your own. The key is part of the figure: it wraps to
  the width, `save_metro_dag()` includes it in the automatic height (16 to
  46 mm for the 18 of those DAGs that need one), `diagnose_metro_dag()` checks
  that it stays on the page, and a comparison has one key for all its panels.
  The "Adjusted for:" subtitle gives each label with its code. The layout
  stays the same, and figures drawn without the argument do not change. A plot
  that patchwork or `ggplot2::ggplotGrob()` draws has no key, so it keeps its
  labels, and the new issue type `codes_dropped` says so: place it with
  `patchwork::wrap_elements(full = as_metro_grob(p))`.
- Plots from `metro_dag()` and `plot_metro_dag()` have a default alt text,
  which `ggplot2::get_alt_text()` returns. It gives the numbers of
  variables and arrows, then names the roles given (exposure, outcome,
  adjustment set, unobserved and selected variables) by display label, at
  most five per role. It infers nothing, and `ggplot2::labs(alt = ...)`
  replaces it. From version 1.53 on, knitr uses it for a plot that a chunk
  shows without `print()`. Otherwise pass it on: as the chunk option
  `fig.alt`, or in Shiny as
  `renderPlot(..., alt = ggplot2::get_alt_text(p))`. Each panel of
  `compare_metro_dags()` has its own alt text. The comparison itself has
  none, and neither has a plot placed with `as_metro_grob()`: give a
  composition its text with `+ ggplot2::labs(alt = )`. Nothing is drawn
  differently.

## Bug fixes

- A `[selected]` variable of a dagitty object keeps its role when its name
  holds a backslash. It was drawn without the role.
- `count_crossings()` and `layout_metrics()` count a crossing at a point
  where both arrows bend in a drawing that is wide for its length. They
  read such a drawing across its causal direction and could miss it.
- The role legend keeps each key's symbol beside its label when a shape
  guide, or a shape scale without labels of its own, is added to the plot.
  `+ scale_shape_discrete()` sorted the keys, so the exposure's symbol could
  be labelled "adjusted", and `+ guides(shape = ...)` drew every key hollow.
  An added shape scale shows the legend's labels unless it is given labels of
  its own, which node-group figures used to replace. In a patchwork
  composition it still shows the keys' internal names, as in 0.3.0: place
  such a plot with `patchwork::wrap_elements(full = as_metro_grob(p))`, or
  give the scale labels of its own. Shape scales that reorder or drop the
  roles, and a shape scale added together with a shape guide, are not
  supported.
- The title, subtitle and caption of a plot with its legend beside the
  drawing are wrapped to the drawing that the fitted legend leaves. They
  were wrapped to the narrower drawing beside the legend as first drawn, so
  a legend moved there by `ggplot2::theme(legend.position = )`, or a long
  group name, could leave them a few letters per line: at 100 mm, the
  six-key causal example with an estimand, its legend moved to the right by
  a theme, was 153 mm tall instead of 45 mm.
- A legend moved beside the drawing by
  `ggplot2::theme(legend.position = "left")` or `"right"` takes one column,
  as `metro_style(legend_position = )` gives it, only when that column, with
  its labels wrapped to the drawing beside it, lies on the page. Otherwise
  it keeps more keys in a row, breaks its longest labels onto two lines, and
  moves keys to further rows only while it stays on the page; a figure too
  narrow for it fails its size checks. In 0.3.0 such a legend, of twelve
  keys at 130 mm or of ten keys and an edge legend at 150 mm, was written
  cut off with no warning.
- With `rank_labels` on a vertical drawing, a y scale added to the plot,
  such as `ggplot2::scale_y_continuous(expand = )`, no longer makes the
  title, or a legend above or below the drawing, wider than the room that
  the rank headers leave. Both were wrapped and arranged for the room beside
  the scale's numbers, which the wider rank headers replace when the plot is
  drawn: at 85 mm a legend key, and the title of a figure with an estimand,
  were written past the right edge of the page with no warning.
- Titles, subtitles and captions stay on the page when it is shorter than
  the figure's natural height: with an automatic export height limited to
  220 mm, a `height` given to `save_metro_dag()`, or the viewport of a
  printed plot, a comparison or a plot placed with `as_metro_grob()` in a
  composition. Such a page narrows the drawing, which keeps its aspect ratio
  and is centred on the page, but the titles were wrapped to the room beside
  the drawing as if it took all of it, so a title ran past the right edge of
  the page, and a caption past its left edge, while `save_metro_dag()` wrote
  the file and `diagnose_metro_dag()` reported no problem. The causal
  example drawn downwards with `rank_labels` and a long `estimand` did so at
  150 to 200 mm, as in 0.3.0. Titles are now wrapped to the room that the
  page, or the cell of a comparison, gives them, aligned as the theme aligns
  them, and to the drawing where that takes no more lines. A word wider than
  that room, or text without spaces such as Chinese or Japanese, is broken
  there.
  Figures on pages as tall as they need do not change. On shorter pages a
  title can take more lines than before, which leaves the drawing smaller,
  most of all in the narrow cells of a comparison with `rank_labels`; some
  figures that were written with their titles off the page now fail their
  size checks.

- `check_metro_adjustment()` refuses a patchwork composition of several
  plots. It used to check only the composition's last panel without saying
  so, so `p1 + p2` and `p2 + p1` could give opposite answers. A composition
  of one plot, such as `p + patchwork::plot_annotation()`, is still checked.
- Adding a ggplot2 component to a comparison from `compare_metro_dags()`,
  such as `cmp + ggplot2::labs(title = "x")`, stops with an error that says
  how to change its panels; it used to return NULL without a word. With R
  older than 4.3 the addition still stops, though the error may come from
  R. A ggplot2 component on the left, as in `labs() + cmp`, is still
  ggplot2's to handle. `plot()` now draws a comparison, as `print()` does.
- Roles inherited from an igraph `role` vertex attribute or a tidygraph `role`
  column should be `"observed"`, `"exposure"`, `"outcome"`, `"adjusted"`,
  `"unobserved"`, `"selected"` or `NA`, as `metro_graph()` requires. Other
  values, such as `"Exposure"` or `"latent"`, were drawn as observed without
  a message; they now give a warning that names the nodes and values, and
  says that role names are lower case or that latent variables are
  `"unobserved"`. The nodes are still drawn as observed.
- `highlight_paths(paths = "biasing")` warns when the conditioning set
  contains a variable that the adjustment criterion forbids, such as a
  mediator or a descendant of a mediator or of the outcome, and names a
  causal path it lies on or descends from. Such over-adjustment need not open
  any biasing path, so an empty view could read as reassurance while
  `check_metro_adjustment()` failed. The warning has class
  `metrodag_overadjustment_warning`, so a figure that adjusts for a mediator
  on purpose can silence it alone. A search stopped at `limit` no longer
  warns about the limit when the set meets the adjustment criterion.
- With several exposures or outcomes, `check_metro_adjustment()` prints its
  result as a joint total effect, and its help page explains what a joint
  check does not establish.
- Names that differ only by white space at their ends, such as `"Smoking"`
  and `"Smoking "` (or a trailing no-break space), stay separate nodes but
  now give a warning that names them, since a stray space silently changes
  `check_metro_adjustment()` results.
- An edge table or matrix with a column of arrows, such as
  `arrow = c("->", "<->", "<-")`, is refused unless they are all `->`. Every
  row is read as an arrow from `from` to `to`, so `Y <- M` was drawn as
  `Y -> M`, and `U <-> X` as `U -> X`, without a message, and
  `check_metro_adjustment()` gave its answer for that graph. The error names
  the first such row and says what to do: swap `from` and `to` for `<-`, and
  replace `A <-> B` by an unobserved common cause with an arrow to each. The
  column is known by its values (`->`, `<-`, `<->` or `--`), never by its
  name. Other columns are ignored, or kept by `metro_graph()`, as before.
- Without Cairo (for example on macOS without XQuartz), EPS export and
  `diagnose_metro_dag(device = "eps")` now work: they failed for every
  figure, because the `postscript()` fallback was opened without the
  figure's font families. A family that the base `pdf()` or `postscript()`
  device cannot draw stops the export with an error that names it, instead
  of failing with "invalid font type" or drawing in another font. SVG export
  without svglite now warns that `grDevices::svg()` draws text as outlines.
- Size errors use the units of the export: with `units = "in"`, an error
  suggests, for example, "Export at least about 1.8 in (45 mm) wide" instead
  of a size in millimetres alone. `diagnose_metro_dag()$min_size` stays in
  millimetres whatever the units, to be passed to `save_metro_dag()` with its
  default `units = "mm"`, and `print()` states it in the units of the call,
  rounded up to a tenth, with the millimetres alongside. A size error for a
  figure less than 25 mm wide adds that `width` is in millimetres, for
  `width = 7` written out of the `ggsave()` habit of inches.
- `save_metro_dag()` refuses a read-only file before drawing, as `ggsave()`
  does. It used to replace it with an ordinary writable file and, on Windows,
  leave a read-only `.metrodag-backup-*` copy beside it. Errors when a file
  cannot be replaced name it and ask whether it is open in another program,
  and if the previous version of a replaced file cannot be deleted, a warning
  names the copy that was kept.
- Unknown arguments get a suggestion when one fits: a synonym (`latent` for
  `unobserved`, `exposures` for `exposure`, `linewidth` for `line_width`), the
  spelling "colour" (`node_group_colors`, `color` in `highlight_paths()` and
  `exposure_color` in `metro_style()`; these two functions now report unknown
  arguments themselves instead of R's "unused argument"), a `metro_style()`
  setting given to the plot, or a close name (`nodesize` for `node_size`).
  Errors about one view of `compare_metro_dags()` start with the view's name,
  and number checks say what they accept, for example "`ncol` must be a
  positive integer".
- `metrodag_examples("random", seed = )` gives the same graph whatever
  random-number generator the session uses; after
  `RNGkind("L'Ecuyer-CMRG")` it drew a different graph. Graphs drawn under
  R's default generator are unchanged, and the caller's random-number state
  is restored as before.
- `layout_metrics()` measures integer coordinates tens of thousands of units
  apart, as a hand-built or rescaled layout can have, as it measures doubles.
  They overflowed in integer products, and it stopped with "missing value
  where TRUE/FALSE needed".

## Clearer inputs, messages and diagnostics

- `save_metro_dag()` refuses to write a figure whose text runs off the
  page: any text that ggplot2 draws around the panel, such as a title,
  subtitle, caption, legend, rank header, axis title, axis label or tag, or
  a label. `diagnose_metro_dag()` reports such text as a new issue type,
  `text_bounds`, which names the text, the edge it crosses and by how much,
  and says what helps. Text is measured where the device draws it, against
  the whole page: in comparisons too, and in patchwork compositions, where
  the text of every plot, added directly, with `as_metro_grob()` or as an
  inset, the composition's own titles and the legends that it collects,
  also into a `guide_area()`, are checked. At 85 mm a long `edge_legend`
  entry, or the first rank header beside a drawing that a legend narrows,
  used to run off the page without a word, and a legend beside the drawing
  taller than the page was cut off at its foot. `on_error = "warn"` writes
  such a figure as it is drawn, without the "Incomplete" mark, and a
  printed plot only warns, so that a small preview still shows it.
  Printing or knitting a patchwork composition, which patchwork's `print()`
  method draws, checks only the labels of its MetroDAG plots, except a plot
  placed with `as_metro_grob()`, which checks all its own text, as it does
  when printed alone. `save_metro_dag()` and `diagnose_metro_dag()` check
  all the text of a composition, as do `grid::grid.draw()` and
  `ggplot2::ggsave()` of one whose last plot is a MetroDAG plot. A label
  that reaches past the margin but stays on the page is still a
  `label_bounds` warning.
- `save_metro_dag()` also refuses four kinds of figure that look finished
  but mislead their readers. A label nearer another station than its own,
  which reads as the name of that variable, used to be exported with a
  warning; `label_association` is now an error for it. It stays a warning for
  a label that can still be read right, because it is only cut off from its
  station by an arrow, or nearer another station than that station's own
  label. A character that the device is certain to lose, as a subscript digit
  in Arial is in a PDF from R for Windows, is an error too (`text_glyph`, see
  below). An arrow that passes within 0.4 mm of a station that it does not
  belong to seems to start or end there, because arrows are drawn almost as
  close to their own stations. It is an error of a new issue type,
  `edge_touch`; only an arrow drawn over another station used to stop an
  export. A legend that covers a station, a label or an arrow, as one drawn
  inside the panel with `ggplot2::theme(legend.position = "inside")` can, was
  exported without a word. It is an error of another new type,
  `legend_overlap`, that names what is covered. Labels and arrows are placed
  as before, so most figures export as they did: of 60 exports of 20 labelled
  DAGs at 85, 120 and 180 mm, five are newly refused, four of them for an
  arrow. The error says what helps, which for an arrow is a larger figure or
  wider rows (`row_spacing`), and for a label now includes `codes = TRUE`.
  `diagnose_metro_dag()` looks for a larger size at which no label is nearer
  another station (`min_size`).
  `on_error = "warn"` writes the figure as it is drawn, without the
  "Incomplete" mark, and a printed plot only warns.
- Where the automatic height of a figure is limited to 220 mm and a taller
  page alone would not give its arrows enough room, the error names a width
  as well as a height. It named a height at which the export could be refused
  again.
- When a figure has several problems, errors and warnings now give the most
  serious one after "First:", such as an arrow that is not drawn before a
  crowded label. They gave the one that was found first.
- A MetroDAG plot too small for its cell in a figure that metrodag does not
  draw itself only warns. That is a plot added directly to a patchwork
  composition that is printed, knitted, or saved with `ggplot2::ggsave()`
  when its last plot is another plot; a plot drawn from
  `ggplot2::ggplotGrob()`, as `gridExtra::grid.arrange()` and
  `cowplot::plot_grid()` draw it; and a plot or comparison placed with
  `as_metro_grob()` inside another grob, such as a patchwork composition,
  `gridExtra::grid.arrange()` or a `gTree`. Such a plot is drawn as
  `on_error = "warn"` draws it, with what fits and a mark such as
  "Incomplete: 2 arrows not drawn" in one corner, and the warning says that
  it is incomplete. A figure placed with `as_metro_grob()` that cannot be
  drawn at all leaves its cell empty, and the warning gives the error.
  These plots used to raise an error while the figure around them was
  drawn. patchwork's `print()` method drops such errors, so a printed
  composition lost the arrows of that plot, and every plot that patchwork
  draws after it, without a word about them: one that started with such a
  plot printed as a blank page. A knitted composition lost its whole
  figure, and, with R 4.6, closing the device afterwards warned "Killing
  locked device". With `gridExtra::grid.arrange()` and in a `gTree` the
  error did reach the user, and is now a warning. A plot printed or drawn
  on its own still stops, and so do `grid::grid.draw()` and
  `ggplot2::ggsave()` of a composition whose last plot is a MetroDAG plot;
  `save_metro_dag()` and `diagnose_metro_dag()` treat a composition as
  before: the export is refused, and every panel's problems are reported.
- Text outside Latin-1, such as subscript digits or Chinese, Hebrew or
  Arabic script, gives a `text_glyph` warning when the device may draw it
  wrongly. The warning names the characters and says what the device does
  with them and what draws them correctly there, and `diagnose_metro_dag()`
  lists it. It is an error that stops an export when a character is certain
  to be lost: when the font lacks it, where metrodag can check the font, or
  when a base device says that it cannot convert it. The base `pdf()` and
  `postscript()` devices, which `ggplot2::ggsave()` and R Markdown's PDF
  documents use, draw characters outside their single-byte encoding as dots
  or similar characters: on Windows, "X" followed by a subscript one becomes
  "X1", and R does not warn. Where R's Cairo draws text without Pango, as in
  R for Windows and macOS, the Cairo devices that `save_metro_dag()` uses
  for PDF and EPS files, and for SVG files without svglite, draw characters
  that the font lacks as empty boxes, draw right-to-left text reversed, and
  do not join or reorder letters as scripts such as Devanagari need. SVG
  files from svglite and PNG files from ragg avoid all of these. On Windows,
  with systemfonts, the font of each text is checked, so Chinese labels with
  `family = "Microsoft YaHei"` export without the warning; on other systems,
  and for fonts that Windows may draw in another font, such as variable
  fonts, every such character is named. A knitr chunk is checked for the
  devices that its `dev` option names, not for the PDF device on which knitr
  records chunks for devices such as `"tiff"`. The warning covers labels,
  rank headers, titles and legend entries. In a composition made with
  patchwork, `gridExtra::grid.arrange()` or `cowplot::plot_grid()`, and in a
  plot drawn from `ggplot2::ggplotGrob()`, it covers only labels and rank
  headers, and it names the characters of rank headers whatever their font,
  as metrodag does not know the theme that draws them; a plot placed with
  `patchwork::wrap_elements(full = as_metro_grob(p))` is checked as it is on
  its own. Dashes, curly quotes and the euro sign, which common text fonts
  have, are not reported.
- A `family` that the optional systemfonts package cannot find gives a
  warning that names the font systemfonts finds instead: devices would draw
  the text in another font without saying so. A family counts as found when
  systemfonts resolves its name to a font of that family, so on Windows the
  names of styles, such as `"Arial Black"` or `"Segoe UI Semibold"`, warn
  too, since devices there draw them in Arial, and so do PostScript names
  such as `"Times"`, which systemfonts resolves to Arial there. The generic
  families `"sans"`, `"serif"` and `"mono"` are not checked. systemfonts is
  a new suggested package.
- `edge_style` checks each setting. In a list, `linetype`, `colour` and
  `width` each take one value, and `NULL` or `NA` leaves a setting unset. A
  data frame may have only the columns `from`, `to`, `linetype`, `colour`
  (or `color`) and `width`, and one without rows styles no arrows. Vectors
  and `NULL` settings stopped with errors about data frames, a `width` of
  `NA` stopped unless another arrow set a width, a misspelt column was
  ignored, and an empty table was reported as naming the arrow `NA -> NA`.
- The text options `fontface`, `lineheight` and `colour` of `metro_dag()`,
  `plot_metro_dag()` and `compare_metro_dags()` are checked when the plot is
  made, with an error that says what each takes, rather than when it is
  drawn. `fontface` takes `"plain"`, `"bold"`, `"italic"`, `"bold.italic"`
  or a number from 1 to 4, so faces that grid also drew, such as
  `"oblique"`, `"symbol"` or `5`, are now refused, as is a negative
  `lineheight`, which drew labels upside down. `NULL` keeps an option's
  default, where `colour = NULL` drew labels in black.
- `save_metro_dag()` refuses `device`, `res` and `family` among its device
  arguments, and `diagnose_metro_dag()` refuses `res` and `family`; its own
  `device` argument still chooses the format. The errors say to use the
  file extension, `dpi`, or `family` in `metro_dag()` instead. These
  arguments failed inside the device, except `family` in PDF and EPS files,
  which set only the font of other plots in a composition.

- Layouts record a format number in `parameters$format`. A layout of a
  format this version does not read, such as one saved with `saveRDS()` by
  a later version, stops with an error when it is drawn or checked, instead
  of drawing wrongly. Layouts made before this version have no number and
  still draw.
- `layout_metrics()`, `plot_metro_dag()` and `count_crossings()` given a
  MetroDAG plot instead of a layout say how to take its layout, with
  `attr(plot, "metrodag_layout")`.
- The deprecated `layering = "shortest"` still works, with its warning, but
  is no longer listed among the choices when another value is refused.
- In a comparison whose panels would be at least 10% wider in fewer columns
  at the same export width, label warnings also say how many, as in "use
  fewer columns (`ncol = 1`)", in their message and in the `suggestion`
  that `diagnose_metro_dag()` reports. Two panels side by side at 120 mm
  can be 48 mm wide each, and 110 mm wide when stacked. The advice is not
  given where fewer columns would leave the panels no wider, as under a
  given export height or the 220 mm limit of automatic heights.
- Where the width limits a left-to-right or right-to-left drawing and the
  figure can be taller, label warnings also say "spread the rows
  (`row_spacing = 1.5`)", in their message and in the `suggestion` that
  `diagnose_metro_dag()` reports. The error for an arrow that passes too
  close to an unrelated station says so if that would clear the station.

## Performance

- `layout_metrics()` is much faster on large layouts, with identical results:
  it compared every pair of straight runs one data-frame row at a time. The
  layout of `metrodag_examples("random", n = 50, probability = 0.12)` is
  measured in 1.1 s instead of 89 s.

## Documentation

- The README, the documentation site, `?metrodag` and the article on coming
  from ggdag or dagitty link to [metrodag in the browser](https://hdbt.github.io/metrodag-web/),
  a web page that draws DAGitty model code without an R installation.
- `?layout_metro_dag` and the algorithm vignette now say how the
  intermediate placement pass compares placements: by their routes after a
  half-grid refinement of the component, made only where
  `2 * route steps * arrows <= 12000`, and not by the routes of the final
  half-grid pass. Layouts are unchanged, except with the internal setting
  that switches the half-grid pass off.

- Each help page opens with a description of two to four sentences, with
  the details after it; `?layout_metro_dag` no longer opens with 177 lines
  of stage rules. Its new section "Search budgets" lists every refinement
  under the name that `layout$parameters$stages` reports, with the most it
  tries and its work budget, and says which stages explicit ranks,
  `ordering = "none"` and `sweeps = 0` skip and what `align` changes. The
  algorithm guide, now titled "Algorithm and constraints", refers to that
  table instead of repeating its numbers. It now describes the third
  starting point that the layout tries after a V-shaped detour, which it had
  left out, and its figures have alt text. Each help page links to the
  others of its reference section, and the examples of `layout_metro_dag()`
  show `direction`, `rank`, `align` and `plot()` of a layout.
- "Preparing figures for publication" shows what happens when a figure does
  not fit: `save_metro_dag()` refuses two analyses side by side in a single
  column, `diagnose_metro_dag()` lists each problem and gives a size that
  fits in `min_size`, and stacking the panels fits the column. It also shows
  a legend entry that runs off the page (`text_bounds`) and a real label
  warning (`label_association`), each with its fix, and its table of
  symptoms names the issue type of each.
- Two new website articles. "Frequently asked questions" covers fonts that
  are not installed, SVG text from svglite and `grDevices::svg()`,
  characters that a device cannot draw, reusing, saving and caching
  layouts, `on_error = "warn"` as a drafting aid, and sizing figures in
  R Markdown and Quarto. "Gallery of annotated DAGs" gives the code that
  draws each of the six annotated DAGs and draws the longitudinal DAG with
  and without `align`. Each caption says whether the adjustment set drawn
  meets the adjustment criterion, as `check_metro_adjustment()` reports.
  The README, the home page and the guides link to it.
- The home page figure and the gallery images have alt text, and the home
  page has a sentence that describes its figure, which the site's
  `llms.txt` now includes.
- "Getting started with metrodag" defines station, arrow, route, rank,
  role, node group and analysis view. The help and the guides write
  "backdoor" and call the package "metrodag", and the help pages and the
  algorithm guide use British spelling. The example of `node_groups` names
  "Socioeconomic factors" instead of "Selection factors": a group never
  encodes selection, which is the role `selected`. The table of common
  adjustments in the README shows how to mirror a drawing top to bottom
  while keeping its padding.
- The vignettes and NEWS no longer link to files that are not in the
  package.
- The help for `adjusted` says that the "Adjusted for:" subtitle restates
  the set and does not check it; the help for `edge_style` says that a
  reused layout does not keep arrow styles. `?layout_metro_dag` lists the
  columns of the `nodes` and `edges` tables.
- A new website article, "Recipes for common causal structures", draws
  confounding and mediation, M-bias, an instrumental variable, selection
  bias, measurement error, and time-varying confounding with
  treatment-confounder feedback. Each recipe passes its roles explicitly.
  With dagitty installed, some test adjustment sets with
  `check_metro_adjustment()` or show open paths with `highlight_paths()`.
- A new website article, "Coming from ggdag or dagitty", maps familiar ggdag
  and dagitty calls to metrodag, draws each minimal adjustment set from an
  explicit `dagitty::adjustmentSets()` call as a view of one layout, and maps
  the DAG reporting recommendations of Tennant et al. (2021) to figure
  features.
- In "Preparing figures for publication", the patchwork example stacks the
  two figures, checks them with `diagnose_metro_dag()` and saves them at
  180 x 180 mm when patchwork is installed; side by side at 180 x 90 mm they
  did not fit. The `highlight_paths()` help example and "Variables,
  adjustment sets, and analysis views" now draw the highlighted figure, and
  the guide notes that the biasing view does not show over-adjustment.
  Several help pages describe their return values in more detail.
- `citation("metrodag")` and the README cite the CRAN release by its DOI,
  doi:10.32614/CRAN.package.metrodag, and link to its CRAN page instead of
  the GitHub repository. `CITATION.cff` gives the DOI and the CRAN page too.
- The package's title is now "Publication-Ready Causal Diagrams in a
  Metro-Map Style", which says what the package draws; it was "Monotone
  Schematic Layouts for Directed Acyclic Graphs". `citation("metrodag")`
  gives the new title.
- A link to the documentation site previews a card with a DAG drawn by the
  package, where it showed only the logo.

## Dependencies

- metrodag now requires igraph 2.0.1 or later and gtable 0.3.4 or later,
  the oldest versions its checks run on. Earlier versions were never tested.

# metrodag 0.3.0

First version released on CRAN.

## Features

- `metro_dag()` draws a causal DAG in one call from an igraph, tidygraph,
  dagitty or ggdag object, an edge matrix or a `from`/`to` data frame;
  `metro_graph()` and `metro_graph_from_adjacency()` build graphs from tables
  and named adjacency matrices.
- Deterministic layered layout (`layout_metro_dag()`) with octilinear routes,
  bounded refinement passes, explicit `rank` and `align` constraints, and
  independent packing of disconnected components. Reorderings of the same
  graph produce identical drawings.
- Analysis annotations (`exposure`, `outcome`, `adjusted`, `unobserved`,
  `unadjusted`, `estimand`) and `node_groups` decorate a fixed layout;
  `compare_metro_dags()` draws aligned panels with one shared legend.
- `metro_style()` returns a style object with the `"publication"`, `"metro"`
  and `"monochrome"` presets and user-adjustable role colours, arrowhead
  geometry, casing width, station scaling and legend labels. `edge_style`
  sets linetype, colour and width for individual arrows.
- Labels, arrowheads and station clearances are measured on the output
  device. `diagnose_metro_dag()` reports fit problems at a given size;
  `save_metro_dag()` exports PDF, SVG, PNG, TIFF and EPS with column-width
  presets, automatic height and atomic file replacement.
- `layout_metrics()` and `count_crossings()` quantify crossings, bends,
  shared tracks, lengths and node/edge collisions.
- Optional `check_metro_adjustment()` tests a total-effect adjustment set with
  dagitty.

- Causal-diagram conventions: `selected` marks variables conditioned on by
  selection (double-outlined squares, imported from DAGitty `[selected]`);
  `bidirected = "latent"` draws DAGitty `A <-> B` arcs as unlabelled
  unobserved common causes; `highlight_paths()` emphasises the arrows on
  open, biasing (open, non-causal and not through another exposure) or causal
  paths given the adjustment and selection set;
  `edge_legend` explains arrow line styles; `rank_labels` adds headers such as
  survey waves; `metro_style(outcome_marker = "ring")` distinguishes the
  outcome by shape, the default in monochrome.

- `as_metro_grob()` returns a grob that wraps titles and places labels at
  draw time, for patchwork and grid layouts; plain `ggplotGrob()` panels now
  keep the plot's default label margins. `on_error = "warn"` draws what fits
  on a small device and reports the problems once; exports stay strict.

## Performance

- Layer ordering is about twice as fast with identical results: sifting
  counts only the crossings between the edges that meet the rank it changes.

- Layout is about twice as fast with identical drawings: the causal example
  takes 1.0 s instead of 2.2 s and a 100-node DAG 32 s instead of 42 s. Crossing
  counts, route merging and obstacle checks are vectorised; a geometry
  snapshot test guards every drawing.

- Layout is about four times as fast again, with identical layouts. Laid out
  one per fresh R session, the 40 graphs of the evaluation corpus take 117 s
  in total instead of 494 s (medians of three runs, each in its own session,
  measured back to back with the previous version): Polzer 25 s instead of
  140 s, Sebastiani 3.9 s instead of 21.9 s and Kampen 3.0 s instead of
  11.5 s. Graphs that took 5 s or more are 2.2 to 5.7 times as fast; graphs
  that took under half a second save at most 0.2 s. The router scores all candidate routes of
  an arrow together, skips stations and track segments out of its reach and
  avoids data-frame overhead in its inner loops, and the crossings-first
  source-placement pass runs only when it could choose a different route.
  Rank-refinement trials, restart variants and layering starts of one
  component reuse a drawing that another of them already made from the same
  start.
- A large layout no longer slows down later layouts in the same R session.
  Route cleanup kept track of candidate routes by name in an environment, and
  R never frees those names: one layout of Polzer left about 88,000 of them
  (50 MB) behind, after which Kampen took 18 to 21 s instead of about 12 s.
- `save_metro_dag()`, `diagnose_metro_dag()` and `print()` build the plot
  fewer times: per export, a single plot is built twice instead of six times
  (four without a legend) and a two-panel comparison six times instead of
  fourteen. An export with an explicit `height` no longer renders a blank
  preflight page, and one with an automatic height draws the content prepared
  while measuring it. Saving or diagnosing a single plot takes 32 to 60% less
  time (16 to 48% less for PNG at the default 600 dpi; the van Kampen figure
  at 180 mm saves as SVG in 0.53 s instead of 1.04 s), a comparison 30 to 50%
  less, and `print()` 8 to 31% less. The output is the same, with two
  exceptions: a layer that draws random numbers, such as `geom_jitter()`
  without a `seed`, draws different ones, and warnings and messages from
  added layers are repeated fewer times (twice per export instead of six
  times, for example).

## Layout

- With automatic ranks, `layout_metro_dag()` also starts from other
  layerings: a minimum-span layering (each node moves to the end of its legal
  rank range on the side with more arrows, until the total arrow span stops
  falling) and the other of the source- and sink-aligned layerings. Each start
  is screened like the existing restarts; the best is then rank-refined and
  relaxed, and kept only when the restart rule still prefers it to the relaxed
  default drawing. On the evaluation corpus this removes the crossing of
  DAGitty's Shrier example and two crossings of a random DAG. The comparison
  is made before the final half-grid pass, and a crossing reduction keeps the
  10% extent allowance measured from the unrelaxed start, so the result can
  have more shared track or a larger area than the default drawing would: a
  random 12-node DAG trades 1.2 units of shared track for one crossing, and a
  random 25-node DAG grows by half its area for five fewer crossings and four
  fewer bends. A DAG where a layering start wins can take up to three times as
  long to lay out.
- The final half-grid routing pass now runs on drawings up to
  `2 * route steps * arrows = 400000` (previously 12000). This removes shared
  track on mid-size graphs such as van Kampen's DAG and DAGitty's Sebastiani
  example (bends 100 to 91, shared track 117 to 48, area 12% smaller), without
  adding crossings or bends.
- The half-grid pass also returns an arrow whose two stations lie on one
  vertical or diagonal track to that track when a sibling claimed it first,
  and reroutes, crossings first, the bending arrows that share it. Five- and
  nine-mediator fans now draw their exposure-mediator-outcome chain straight on
  the station line: with five mediators, 0 crossings and 12 bends instead of 4
  and 14; with nine, 11 crossings instead of 21. An eleven-mediator fan is
  unchanged. Van Kampen's DAG goes from 35 to 33 bends; one random 15-node DAG
  keeps its crossings and bends but draws about 3% longer lines in a 5% larger
  area. Because this attempt roughly doubles the pass, it is made only up to
  `2 * route steps * arrows = 250000`.
- Explicit ranks (`rank` without `align`) no longer switch off fan
  straightening, the alternative starting points or the source and intermediate
  placement passes. These now run with moves that keep every node in its
  supplied rank; rank reassignment and the other layerings stay off, and
  `align` keeps the previous behaviour. Re-running seven test graphs with their
  own automatic layers as `rank` gives 34 crossings and 127 bends in total
  instead of 37 and 144, and no graph is worse on either. As for automatic
  ranks, a start may spend up to 5% more line length and 10% more of either
  extent to remove crossings. Ranked layouts take about twice as long as
  before on these graphs (up to about six times on small ones), and some now
  take longer than the automatic layout of the same graph. `?layout_metro_dag` documents what explicit ranks constrain.
- `layout$parameters$stages` records, for each refinement stage, whether it
  ran, was skipped or partly skipped by its work budget, was not applicable or
  was disabled; `print()` lists the stages a work budget skipped. The
  evaluation report now reports how often each stage ran on the evaluation
  corpus, and how many of the crossings already arise in the layer ordering,
  before any arrow is routed.
- Over the 40-graph evaluation corpus, crossings fall from 1238 to 1229 and
  bends from 1635 to 1611. These passes made layout 17% slower when they were
  added; the speed-ups under Performance more than make up for it.

## Rendering

- Labels stay beside their own stations. Placement now prefers touching a
  route over a slot nearer another station,
  and `diagnose_metro_dag()` reports any remaining `label_association`
  problems. Across the gallery, five DAGitty examples and a mediator fan,
  diagnosed as PNG at 300 dpi, labels that read as another station's fell
  from 25 to 7 of 76 at 85 mm, from 9 to 0 of 98 at 120 mm and from 2 to 0 of
  110 at 180 mm. Labels touching a route rose from 12 to 21 at 85 mm and from
  2 to 7 at 120 mm, and stayed at 0 at 180 mm. The counts cover the figures
  that fit at each width (9, 11 and 12 of 12, before and after); the
  benchmark script `inst/benchmarks/label_association.R` in the source
  repository reproduces them. Narrower rewrapping of colliding labels breaks
  only at spaces. With the later placement changes below, the same benchmark
  has 1 such label of 76 at 85 mm, while labels touching a route stay at 21, 7
  and 0. With DejaVu Sans as the sans font it has 4 at 85 mm (previously 3).
- Labels are no longer placed on the far side of another arrow, cut off from
  their own station, when a slot on the station's side is clear. Where no
  such slot exists, a cut-off label is still preferred to one drawn across a
  route, and one within 7 mm of its station's rim, which still reads as its
  own, is preferred to one farther out. `diagnose_metro_dag()` reports a label
  left cut off more than 7 mm from its station as a `label_association`
  warning naming the separating arrow ("The label of R is cut off from its
  station by arrow U -> O").
- Labels keep clear of routes they do not touch. A slot within 1.5 mm of a
  route costs more the nearer it is, a third as much for the station's own
  routes, and slots more than 3 mm from the station rim cost more too, so this
  moves a label only a little. Over 414 labels (the gallery, five DAGitty
  examples, a mediator fan and two random graphs at 85, 120 and 180 mm, PNG
  at 150 dpi), labels within 0.6 mm of a route they do not touch fell from 51
  to 20, cut-off labels from 36 to 30 and labels across another station's
  arrow from 25 to 21.
- Labels stay beside their own stations on the more compact round 2 layouts.
  A label whose cheapest slot lies more than 3 mm from its station and nearer
  another station moves only to a slot that reads as its own and touches no
  other station or arrow, if one costs little more; otherwise it stays where
  it is. The fallback reflow of colliding labels now also counts labels that
  read as another station's, at the weight of four route crossings and less
  than covering a station. On the 414 labels, those nearer another station at
  85 mm fell from 7 to 5. In `compare_metro_dags()` panels of the gallery at
  120 mm (60 mm per panel), drawn from the same layouts by the previous
  renderer and this one, they fell from 61 to 57, while labels over another
  station rose from 18 to 22 rows.
- Labels without spaces, such as DAGitty's `IntraGameProprioception`, also
  wrap at camelCase boundaries. A number stays with the letters before it and
  with lowercase letters after it (`Covid19|Severity`,
  `Exposure3rd|Trimester`). Where two lines would put a label beside another
  station, the reflow tries it on one line. Over 16 figures with camelCase
  names at 85, 120 and 180 mm, labels on a route fell from 119 to 67 and labels
  nearer another station from 16 to 10. DAGitty's Shrier example has no label
  nearer another station from 80 to 120 mm on PNG, SVG or PDF; the previous
  version had 10 over those 28 drawings (with DejaVu Sans, 2 against 9).
- Label placement is faster: printing the six gallery figures to PDF takes
  5.4 s instead of 16.3 s at 85 mm and 3.9 s instead of 8.0 s at 180 mm.
- A title, subtitle or caption next to the drawing, and the legend, keep the
  5 mm margin into which labels may extend; labels no longer overprint the
  adjustment subtitle at single-column width.
- Size errors name the dimension that helps ("Increase the export width")
  instead of suggesting a taller figure that `coord_equal()` cannot use, and
  estimate the size needed ("Export at least about 180 mm wide"), allowing
  for the 220 mm automatic-height limit, an explicit height and `scale`.
  `diagnose_metro_dag()` returns a size that it has checked by rendering as
  `min_size`, for example 180 mm for van Kampen's DAG, which fits from
  155 mm. Panels of compositions get general advice.

- Arrows that fan into a busy station no longer form S-shaped hooks as often.
  Only attachments that are too close together are spread, so an arrow with
  room keeps its bearing; and a displaced arrival joins its port where its
  route has already moved to that side, turning one way only. With the
  arrowhead spacing below, hooked arrows across the gallery, node-groups and
  five DAGitty figures at 180 and 240 mm fall from 64 to 13 of 332 (gallery 32
  to 0); 11 of the 13 are in van Kampen's DAG. The benchmark script
  `inst/benchmarks/arrow_hooks.R` in the source repository reproduces the
  counts.
- Arrowheads converging on a station are spaced by their size. Neighbouring
  tips keep up to one arrowhead width (`2 * arrow_length * sin(arrow_angle)`)
  of arc, and each pair keeps clear of its own two route widths; arrivals
  already on different octilinear bearings, whose outlines clear at 45
  degrees, keep their ports when no other arrival at the station has to move.
  An arrival moves to a wider port only where its route still reaches it
  without an S-bend, a fold or lost clearance; each moved port is tried before
  it is used. Where such ports cannot keep the heads apart their outlines may
  touch, and only where filled heads would merge are arrows bent further. A
  straight arrival a few degrees off its port tilts its last run (at most 3
  degrees at the head base) instead of an S-bend. Across the gallery, five
  DAGitty examples and a mediator fan at 85 to 240 mm, tip pairs closer than 1
  mm fall from 62 to 0 and hooked arrows from 107 to 56. A few arrows at very
  crowded stations still gain a hook where their heads would otherwise merge:
  on a 93-figure test set, 21 arrows gained a hook and 256 lost one (576 hooks
  instead of 808).
- Large exports join arrows to a shared track up to three grid steps back (at
  least 20 mm, as before), so a 240 or 300 mm figure draws the joins a 180 mm
  one does. Routes wider than 0.7 mm, such as highlighted paths, are smoothed
  into their stations like thin ones.
- `diagnose_metro_dag()` reports a new warning, `arrowhead_overlap`, for each
  station whose arrowheads still overlap, outlines included: typically a
  small station with many arrivals from one side, or wide routes. Enlarge the
  station with `node_size` or `metro_style(station_scaling = "degree")`;
  arrivals from one side may need a much larger station (a six-parent star
  clears from `node_size = 8`). Another export size can clear the warning or
  cause it.
- `diagnose_metro_dag()` also returns `routes`, the drawn arrow shafts in
  millimetres.

## Clearer inputs, messages and diagnostics

- Display labels travel with the layout. Labels given to `metro_dag()`,
  `plot_metro_dag()` or `compare_metro_dags()` are stored in the returned
  layout, so `metro_dag(attr(p, "metrodag_layout"), ...)` and comparisons of
  a reused layout keep them, including in the "Adjusted for:" subtitle.
  `labels = FALSE` hides labels in one plot without clearing them. A named
  `labels` vector changes only the nodes it names; the others keep labels
  imported from ggdag, DAGitty or an igraph `label` attribute. A named factor,
  as read from a node table, works as a character vector does, also as
  `ggdag::dagify(labels =)`.
- Named `rank_labels` are matched to ranks by name (the `rank` values, or
  layer numbers for layouts computed without `rank`) instead of by position.
  The layout keeps the `rank` values named by node.
- The "Adjusted" legend key appears only when a station is drawn as adjusted,
  in single plots and in comparisons.
- Edge matrices with columns named `from` and `to` are read by name, as data
  frames are, so `as.matrix(df[, c("to", "from")])` no longer reverses every
  arrow. Other two-column matrices are still read by position, except that one
  naming only its first column `to`, or only its second `from`, is rejected.
- Errors name the inputs at fault: the self-loop, repeated arrow or cycle
  (shown as a path such as `A -> B -> C -> A`, with arrows whose removal
  makes the graph acyclic, each on a cycle and, unless the cyclic part is very
  large, none redundant; a single reversed arrow is named alone); missing or
  empty edge endpoints, by row; arrows whose
  ranks do not increase, and nodes missing from `rank` or named in it but
  absent from the graph (such names used to be ignored); unknown names in
  `labels`, roles, `label_nudge`,
  `node_groups`, `edge_style` and `rank_labels`, with a hint when a display
  label was used in place of a node name; and the node and roles of a role
  clash, including roles inherited from a reused layout. Unsupported or empty
  inputs say what was received and what is accepted, with hints for DAGitty
  text and lists. Numeric role values such as `exposure = 1` work, and
  `edge_style` keys may have spaces around the arrow. Node names that contain
  `->` work in `edge_style` keys and in `highlight_paths()`; a key that could
  name two arrows asks for spaces around the arrow or a data frame.
  `highlight_paths()` checks its own `colour` and `linetype`, and
  `colour = NULL` keeps each arrow's colour. A tidygraph
  graph whose node table has columns but no `name` column gets a message that
  its nodes are numbered in row order.
- `metro_dag()` reports unknown arguments as its own, and `title`, `subtitle`
  or `caption` get a hint to use `estimand` or `ggplot2::labs()`. `?metro_dag`
  documents the appearance arguments it passes to `plot_metro_dag()`.
- Label warnings (`label_overlap`, `label_route`, `label_bounds`,
  `label_station`) name the first label and the label, arrow or station it
  meets, and how many labels are affected.
- `compare_metro_dags()` gains `legend = FALSE`. Comparisons that do not fit
  give a figure size ("Export at least about 120 mm wide"), and
  `diagnose_metro_dag()$min_size` is estimated and checked for them, unless
  their panels are too narrow to draw at all. When the
  automatic height was limited to 220 mm, the error says so and gives the
  height to pass.
- `print()` and `grid.draw()`, including `grid.draw()` of a grob from
  `as_metro_grob()` drawn on its own, raise drawing problems after drawing
  returns, so closing the device no longer warns "Killing locked device". A
  knitr chunk keeps the part of a figure that was drawn, and a figure that an
  error stopped entirely leaves no blank image (unless it was printed with
  `vp`, or is a grob with its own viewport or graphical parameters). Drawing
  a figure again elsewhere, or replaying it at another size, reports its
  problems again; grid redrawing the page in place does not.
- The role legend is always drawn above an `edge_legend`, after any legend
  given a lower `order`; their order used to vary between R sessions.
- `?diagnose_metro_dag` lists every issue type with its severity, meaning and
  usual remedy.
- Test files run in parallel. The rank-header test passes on ggplot2 3.4, the
  algorithm vignette and the benchmark report state the current budgets and
  crossing definition, and the README and analysis-views vignette document
  the `selected` role.

## Tests

- The full suite (`NOT_CRAN=true`) takes 8 minutes instead of 26 with
  testthat's two worker processes, and the CRAN selection of 20 files 43 s
  instead of 95 s. Besides the faster layouts, tests that change only
  annotations, styles, labels or export sizes lay a graph out once and pass
  the layout to `metro_dag()`, and where direction is not what a test is
  about, one layout is turned to each direction; a rotation test checks that
  a turned layout equals a fresh one.
- Shared helpers replace duplicated scaffolding (`helper-layouts.R`,
  `helper-stages.R` and `helper-svg.R`), and one test checks that five kinds
  of failed export leave an existing SVG, PDF or PNG file untouched.

## Changes before release

- `layout_metro_dag()` now defaults to `direction = "right"`, matching
  `metro_dag()`. The unused `seed` argument was removed; ties are broken by
  node name.
- The legend reads "Observed" unless an adjustment set was specified, and
  high-degree stations grow at most 1.5 times the base diameter by default
  (`station_scaling = "capped"`).
- Alignment groups now also fix a node that is alone in its rank; previously
  it could be slid off its group's line towards its neighbours.
- Patchwork compositions export completely. `ggsave()` and `save_metro_dag()`
  previously drew only the last MetroDAG panel, because patchwork copies the
  last plot's class. `save_metro_dag()` and `diagnose_metro_dag()` now accept
  compositions (with an explicit `height`) and check every MetroDAG panel as
  strictly as a single figure, reporting problems that patchwork would
  otherwise swallow.
- `highlight_paths()` no longer misses open paths in dense graphs: the path
  search reports when it stops at the new `limit` argument (default 10,000
  instead of a silent 1,000), and whether any open path exists is decided
  exactly. `paths = "biasing"` highlights only open non-causal paths, the path
  table gains a `causal` column, and bidirected arcs read as `X <-> Y`. It
  also works on plots whose `edge_style` was a data frame.
- Nodes drawn for bidirected arcs stay unobserved when `unobserved` is given
  and cannot take another role. Explicit `rank` values are needed only for
  visible variables, and `rank_labels` counts only ranks with visible nodes.
- Rank headers are drawn as axis labels, between the drawing and any title,
  subtitle or legend, instead of over them. They follow `coord_flip()`, no
  longer cause false `station_bounds` errors with `clip = "on"`, and
  `diagnose_metro_dag()` reports headers that overlap. Layouts that pack
  disconnected components side by side now ask for explicit `rank` values
  rather than placing headers out of order.
- Automatic label wrapping keeps words whole ("Socioeconomic" no longer
  becomes "Socioeconomi" / "c") and breaks identifiers after `_`, `.`, `-` or
  `/`.
- `compare_metro_dags()` passes layout arguments such as `rank` and
  `bidirected` to the layout; `check_metro_adjustment()` accepts
  `bidirected`; `layout_metro_dag()` accepts edge tables. Unknown or
  abbreviated arguments are named in the error, and `rank` given to
  `plot_metro_dag()` is no longer taken as `rank_labels`. `edge_style`
  linetypes are validated when the plot is built.
- Works with ggplot2 3.4 again (`legend.key.spacing.x` needs 3.5). The
  geometry snapshot is included in the package build so that `R CMD check`
  compares it, and `citation("metrodag")` gives the release year rather than
  the current year.
- `count_crossings()` and `layout_metrics()` count a crossing only where one
  arrow passes to the other side of another. Two arrows that leave or enter
  the same station and then part, touch, or share a section and leave it on
  the sides they entered are no longer counted, so a star-shaped tree has no
  crossings. The count is the same in every direction. Layout refinement
  still compares contact points, so drawings do not change.
- Layouts no longer depend on the session's collation locale: ties between
  node names are broken in C-locale (radix) order everywhere.
- Compositions made with `wrap_elements()` are checked panel by panel too,
  errors inside them are raised rather than lost, and `as_metro_grob()`
  rejects compositions with a pointer to `wrap_elements()`. Highlighted path
  searches report truncation exactly, and arguments passed on through `...`
  (as by `plot()`, `autoplot()` and `compare_metro_dags()`) are checked by
  name.
- Exports and diagnoses no longer depend on what was exported earlier in the
  same session. R's graphics engine can, at random, give a newly opened device
  the text metrics of one closed earlier: after a 300 dpi PNG export, a PDF or
  EPS export of the same figure was sometimes measured with the PNG's metrics,
  so that its page came out up to 6.7 mm taller, and `diagnose_metro_dag()`
  reported sizes that varied the same way. MetroDAG plots, comparisons and the
  compositions that `save_metro_dag()` and `diagnose_metro_dag()` draw now
  refresh those metrics on their own device before measuring anything, and
  so does `grid.draw()` or `ggplot2::ggsave()` of a composition whose last
  plot is a MetroDAG plot. Not covered are `print()` of a composition,
  `grid.draw()` or `ggsave()` of one ending in another plot, which patchwork
  draws alone, and a plot converted with `ggplot2::ggplotGrob()` (as gridExtra
  and cowplot do); `as_metro_grob()` is covered.
- metrodag requires R 4.1.0 or later.
