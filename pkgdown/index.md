<div class="md-hero">
<div class="md-hero-text">
<p class="md-hero-eyebrow">R package for causal diagrams</p>
<h1 class="md-hero-title">Causal DAGs that are ready for publication.</h1>
<p class="md-hero-lede">metrodag places variables, routes arrows like a metro map, and
sizes every label for the width your journal prints. You don't need to place
nodes by hand.</p>
<div class="md-hero-actions">
<a class="btn md-btn-primary" href="articles/metrodag.html">Get started</a>
<a class="btn md-btn-ghost" href="https://hdbt.github.io/metrodag-web/">Draw in your browser</a>
<a class="btn md-btn-ghost" href="#gallery">See the gallery</a>
</div>
<pre class="md-hero-install"><code>install.packages("metrodag")</code></pre>
</div>
<div class="md-hero-figure md-views">
<div class="md-views-head">
<p class="md-views-kicker">One layout, three analyses</p>
<div class="md-views-tabs">
<input type="radio" name="md-view" id="md-view-pick-1" class="md-views-pick md-views-pick-view" />
<label for="md-view-pick-1" class="md-views-tab md-views-tab-1">Unadjusted</label>
<input type="radio" name="md-view" id="md-view-pick-2" class="md-views-pick md-views-pick-view" />
<label for="md-view-pick-2" class="md-views-tab md-views-tab-2">Adjusted</label>
<input type="radio" name="md-view" id="md-view-pick-3" class="md-views-pick md-views-pick-view" />
<label for="md-view-pick-3" class="md-views-tab md-views-tab-3">Unobserved confounder</label>
<input type="radio" name="md-view" id="md-view-auto" class="md-views-pick" checked />
<label for="md-view-auto" class="md-views-tab md-views-resume">Play</label>
</div>
</div>
<div class="md-views-stage" role="img" aria-label="One DAG of alcohol use and coronary events, drawn three times on the same layout. Unadjusted: three backdoor paths are open. Adjusted for household income, baseline health and smoking: every backdoor path is blocked. Baseline health unobserved: its backdoor path stays open. No variable moves between the views.">
<div class="md-view md-view-1"><img src="views/alcohol-unadjusted.svg" alt="Unadjusted analysis of alcohol use and coronary events: three backdoor paths are open, drawn in red." /></div>
<div class="md-view md-view-2"><img src="views/alcohol-adjusted.svg" alt="Analysis adjusted for household income, baseline health and smoking: every backdoor path is blocked." /></div>
<div class="md-view md-view-3"><img src="views/alcohol-unobserved.svg" alt="Analysis with baseline health unobserved, adjusted for household income and smoking: the backdoor path through baseline health stays open, drawn in red." /></div>
</div>
<div class="md-views-captions" aria-hidden="true">
<p class="md-views-caption md-views-caption-1">No adjustment: three backdoor paths from alcohol use to coronary events stay open.</p>
<p class="md-views-caption md-views-caption-2">Adjusting for income, baseline health and smoking blocks every backdoor path.</p>
<p class="md-views-caption md-views-caption-3">Baseline health is unobserved, so its backdoor path cannot be blocked.</p>
</div>
<div class="md-views-legend" aria-hidden="true">
<span class="md-views-key"><span class="md-key md-key-exposure"></span>Exposure</span>
<span class="md-views-key"><span class="md-key md-key-outcome"></span>Outcome</span>
<span class="md-views-key"><span class="md-key md-key-adjusted"></span>Adjusted</span>
<span class="md-views-key"><span class="md-key"></span>Observed, not adjusted</span>
<span class="md-views-key"><span class="md-key md-key-unobserved"></span>Unobserved</span>
<span class="md-views-key"><span class="md-key md-key-path"></span>Open backdoor path</span>
</div>
</div>
</div>

The figure above draws one DAG of alcohol use and coronary events on a
single layout for three analyses, so that no variable moves between them:
without adjustment, three backdoor paths are open; adjusting for household
income, baseline health and smoking blocks them all; and with baseline health
unobserved, its backdoor path stays open.

## Start with a small graph

```r
library(metrodag)

edges <- data.frame(
  from = c("C", "C", "X", "X", "M"),
  to   = c("X", "Y", "M", "Y", "Y")
)
p <- metro_dag(edges, exposure = "X", outcome = "Y", adjusted = "C")
p
save_metro_dag("dag.pdf", p, width = 180)
```

The [getting-started guide](articles/metrodag.html) develops this example into a
labelled smoking and lung cancer diagram, explains the inputs, and checks the
export. With `align = c("X", "Y")`, the arrow from exposure to outcome becomes
[one straight line](articles/publication.html#draw-the-main-effect-as-a-straight-line).
Install metrodag from CRAN with `install.packages("metrodag")`, or the
development version with `remotes::install_github("hdbt/metrodag")`.

## Fit long labels in a narrow column

In a single journal column, long labels can run into arrows. Add `codes = TRUE`
to draw a short code at each station instead and list the labels in a key below
the drawing. The layout stays the same:

<img src="views/labels-and-codes.svg" width="100%" alt="One DAG of alcohol use and coronary events drawn twice at 85 mm. Left, with labels at the stations: the label Systolic BP rise meets an arrow. Right, with codes = TRUE: one letter stands at each station, no text meets an arrow, and a key below the legend gives the label of each letter." loading="lazy" />

Both drawings are 85 mm wide in print, with `row_spacing = 1.5`.
`fit_metro_dag()` finds such settings for you: it tries wider rows, smaller
labels and codes in turn, and returns the first version that fits the width.
[Fit a single column](articles/publication.html#fit-a-single-column) shows the
code and how to choose your own codes.

## Gallery {#gallery}

Six annotated teaching models, drawn with the default style; the
longitudinal model also fixes its survey waves and aligns its repeated
measures. Click a figure to open the full-size SVG, or see the
[gallery](articles/gallery.html) for the code that draws each. Their roles and
adjustment annotations are illustrative: in the statin and obesity models,
unmeasured confounding leaves no set of measured variables that meets the
adjustment criterion for the total effect, so the sets drawn there do not
meet it either; in the other four models, the set drawn meets it.

<div class="md-gallery">
<div class="md-gallery-item">
<a href="gallery/annotated_01_alcohol_heart.svg"><img src="gallery/annotated_01_alcohol_heart.svg" alt="DAG of alcohol and coronary heart disease, drawn from left to right: parallel mediators and three observed common causes. Exposure: Usual alcohol use. Outcome: Coronary events. Adjusted: Household income, Baseline health and Smoking at baseline." loading="lazy" /><span>Alcohol and coronary heart disease</span></a>
</div>
<div class="md-gallery-item">
<a href="gallery/annotated_02_air_pollution.svg"><img src="gallery/annotated_02_air_pollution.svg" alt="DAG of air pollution and asthma attacks, drawn from left to right: long bypass arrows and two routes into respiratory infections. Exposure: PM2.5 exposure. Outcome: Asthma attacks. Adjusted: Household income, Household gas cooking and Distance to main road." loading="lazy" /><span>Air pollution and asthma attacks</span></a>
</div>
<div class="md-gallery-item">
<a href="gallery/annotated_03_sugary_drinks.svg"><img src="gallery/annotated_03_sugary_drinks.svg" alt="DAG of sugary drinks, body fat and HbA1c, drawn from left to right: several converging parents and a latent common genotype. Exposure: Sugary drinks. Outcome: HbA1c level. Adjusted: none. Unobserved: Metabolic genotype." loading="lazy" /><span>Sugary drinks, body fat and HbA1c</span></a>
</div>
<div class="md-gallery-item">
<a href="gallery/annotated_04_statin_events.svg"><img src="gallery/annotated_04_statin_events.svg" alt="DAG of statin therapy and vascular events, drawn from left to right: a longer mediation chain with healthy-user confounding. Exposure: Statin therapy given. Outcome: Vascular events. Adjusted: Household income, Comorbidity profile and Age at baseline visit. Unobserved: Health consciousness." loading="lazy" /><span>Statin therapy and vascular events</span></a>
</div>
<div class="md-gallery-item">
<a href="gallery/annotated_05_obesity_admission.svg"><img src="gallery/annotated_05_obesity_admission.svg" alt="DAG of obesity, hospital admission and heart failure, drawn from left to right: dense pathways, latent confounding and a downstream collider. Exposure: Obesity class. Outcome: Heart failure onset. Adjusted: Educational attainment. Unobserved: Underlying frailty." loading="lazy" /><span>Obesity, hospital admission and heart failure</span></a>
</div>
<div class="md-gallery-item">
<a href="gallery/annotated_06_longitudinal.svg"><img src="gallery/annotated_06_longitudinal.svg" alt="DAG of blood pressure and creatinine across three waves, drawn from left to right: fixed wave ranks, cross-lagged arrows and a long mediated path. Repeated measures are aligned in two rows. Exposure: Systolic pressure: wave 2. Outcome: Creatinine: wave 3. Adjusted: Household income, Diabetes duration, Systolic pressure: wave 1 and Creatinine: wave 1." loading="lazy" /><span>Blood pressure and creatinine across three waves</span></a>
</div>
</div>

## Choose a guide

| What you want to do | Read |
|:--|:--|
| Try metrodag without installing R | [Draw a DAG in your browser](https://hdbt.github.io/metrodag-web/) |
| Create your first graph | [Getting started](articles/metrodag.html) |
| Show observed and unobserved variables, adjustment, and custom groups | [Variables and analysis views](articles/analysis-views.html) |
| Compare DAGs that make different assumptions | [DAGs on one shared layout](articles/analysis-views.html#compare-dags-with-different-assumptions) |
| Prepare a figure for a paper | [Publication figures](articles/publication.html) |
| Write path coefficients or other text on the arrows | [Write on the arrows](articles/publication.html#write-on-the-arrows) |
| Draw a standard structure such as M-bias, an instrument or selection bias | [Recipes for common causal structures](articles/recipes.html) |
| See larger diagrams with the code that draws them | [Gallery of annotated DAGs](articles/gallery.html) |
| Draw model code from dagitty.net | [Starting from DAGitty](articles/analysis-views.html#starting-from-dagitty) |
| Move from ggdag or dagitty | [Coming from ggdag or dagitty](articles/coming-from-ggdag.html) |
| Fix fonts, speed up layouts, or size figures in R Markdown | [Frequently asked questions](articles/faq.html) |
| Understand layout decisions and limitations | [Algorithm and constraints](articles/algorithm.html) |
| Look up an argument | [Function reference](reference/index.html) |

## How metrodag differs from other DAG tools

- **Layout and drawing are separate.** `layout_metro_dag()` computes the
  geometry; `metro_dag()` and `plot_metro_dag()` draw it. To show several
  analyses of one graph, reuse `attr(p, "metrodag_layout")` instead of
  recomputing the layout.
- **Roles are annotations you supply.** `exposure`, `outcome`, `adjusted`,
  `unobserved` and `selected` are never inferred from the graph, and they never
  move nodes or arrows.
- **`estimand` is a label, not a check.** Call `check_metro_adjustment()`
  (requires dagitty) to test an adjustment set and, if it fails, to see why;
  plotting never runs it.
- **metrodag is not built on ggdag.** dagitty and ggdag objects are accepted as
  input, but metrodag draws its own layers: restyle with `metro_style()` and
  `edge_style` rather than ggdag geoms. Ordinary ggplot2 additions such as
  `ggplot2::labs()` still work.
- **Text is measured on the output device.** `ggplot2::ggsave()` works, but
  `save_metro_dag()` adds journal column widths and automatic height, and
  refuses to write a figure that cannot fit every arrow or keep its text on
  the page, or that has a label or an arrow at the wrong station, text on an
  arrow without a clear place, characters that the font lacks or a legend over
  the drawing. Check the figure with `diagnose_metro_dag()` at its final width
  and format.

## Cite metrodag

Use `citation("metrodag")` in R or copy the BibTeX entry from the
[authors and citation page](authors.html).

## From a graph to a defensible figure

The graph records your causal assumptions; annotations describe the selected
analysis. Drawing a DAG does not establish that an effect is identified.
Optional DAGitty checks assess a total-effect adjustment set under the assumed
graph. Device diagnostics separately check whether the drawing fits its output
size. The guides explain how to use both checks and interpret their limits.
