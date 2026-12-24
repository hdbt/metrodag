# Link preview card for the website and the GitHub repository: the logo and a
# one-line description beside the alcohol gallery DAG, drawn by metrodag itself.
# GitHub asks for 1280 x 640 px; other sites crop a 2:1 image to about 1.91:1,
# so nothing sits within 40 px of an edge.
# From the package root: R CMD INSTALL . && Rscript data-raw/social_card.R
# Needs the png and ragg packages. The text is set in the device's sans font
# (Arial on Windows, where the committed card was drawn).
library(metrodag)
library(grid)

navy <- "#1F2A36"
soft <- "#5B6775"
tint <- "#F3F6F9"
rule <- "#E3E8EE"

source("tests/testthat/helper-gallery.R")
alcohol <- .metro_gallery_examples[[1L]]
stopifnot(identical(alcohol$id, "01_alcohol_heart"))
dag <- metro_dag(alcohol$edges, labels = alcohol$labels,
  exposure = alcohol$exposure, outcome = alcohol$outcome,
  adjusted = alcohol$adjusted) + ggplot2::labs(subtitle = NULL)

# The card is laid out in pixels, measured from the top left corner.
card_w <- 1280
card_h <- 640
panel <- 470    # width of the text panel
margin <- 56    # left edge of the logo and the text
gap <- 24       # white space around the DAG
dag_w <- card_w - panel - 2 * gap
dag_h <- card_h - 2 * gap

# Fewer millimetres under the same pixels make the DAG's text larger. At 184 px
# per inch the DAG has 105 mm by 82 mm, about the least room in which it is
# drawn without conflicts: near 100 mm a label crosses an arrow.
res <- 184
check <- diagnose_metro_dag(dag, width = dag_w / res * 25.4,
  height = dag_h / res * 25.4, device = "png")
if (!check$ok || nrow(check$issues) > 0L) {
  print(check)
  stop("The DAG does not fit the card; lower `res` to give it more room.")
}

px <- function(size) size * 72 / res   # font size in px to points
left <- function(x) unit(x / card_w, "npc")
top <- function(y) unit(1 - y / card_h, "npc")
across <- function(w) unit(w / card_w, "npc")
down <- function(h) unit(h / card_h, "npc")

mono <- "mono"
if (requireNamespace("systemfonts", quietly = TRUE)) {
  installed <- unique(systemfonts::system_fonts()$family)
  mono <- c(intersect(c("JetBrains Mono", "Cascadia Mono", "Consolas",
    "DejaVu Sans Mono"), installed), mono)[1L]
}

logo <- png::readPNG("man/figures/logo.png")

dir.create("pkgdown/assets", recursive = TRUE, showWarnings = FALSE)
ragg::agg_png("pkgdown/assets/card.png", width = card_w, height = card_h,
  units = "px", res = res, background = "white")

grid.rect(left(0), top(0), across(panel), down(card_h), just = c("left", "top"),
  gp = gpar(fill = tint, col = NA))
grid.lines(left(c(panel, panel)), top(c(0, card_h)), gp = gpar(col = rule, lwd = 1.5))

grid.raster(logo, left(margin), top(48), height = down(236), just = c("left", "top"))

heading <- gpar(col = navy, fontsize = px(41), fontface = "bold")
grid.text("Publication-ready", left(margin), top(360), just = c("left", "bottom"), gp = heading)
grid.text("causal DAGs in R", left(margin), top(410), just = c("left", "bottom"), gp = heading)

detail <- gpar(col = soft, fontsize = px(22))
grid.text("Deterministic metro-map layouts,", left(margin), top(462),
  just = c("left", "bottom"), gp = detail)
grid.text("sized for journal figures", left(margin), top(492),
  just = c("left", "bottom"), gp = detail)

grid.roundrect(left(margin), top(532), across(panel - 2 * margin), down(52),
  just = c("left", "top"), r = unit(px(8), "pt"),
  gp = gpar(fill = "white", col = rule, lwd = 1.5))
grid.text("install.packages(\"metrodag\")", left(margin + 18), top(558),
  just = c("left", "centre"), gp = gpar(col = navy, fontsize = px(20), fontfamily = mono))

# The DAG is drawn on the card's own device, so its labels are measured there.
pushViewport(viewport(left(panel + gap), top(gap), across(dag_w), down(dag_h),
  just = c("left", "top")))
grid.draw(as_metro_grob(dag))
popViewport()

invisible(dev.off())
