# The figure of the README and the home page that shows what `codes` does: the
# alcohol gallery DAG twice at 85 mm, a single journal column, with its labels
# at the stations and with codes there and the labels in a key. Both columns
# are drawn at their printed size from one layout and differ only in `codes`.
# From the package root: R CMD INSTALL . && Rscript data-raw/codes_figure.R
library(metrodag)
library(grid)

source("tests/testthat/helper-gallery.R")
alcohol <- .metro_gallery_examples[[1L]]
stopifnot(identical(alcohol$id, "01_alcohol_heart"))
labelled <- metro_dag(alcohol$edges, labels = alcohol$labels,
  exposure = alcohol$exposure, outcome = alcohol$outcome,
  adjusted = alcohol$adjusted, row_spacing = 1.5)
coded <- metro_dag(attr(labelled, "metrodag_layout"), row_spacing = 1.5,
  codes = TRUE)

reports <- lapply(list(labelled = labelled, coded = coded),
  diagnose_metro_dag, width = 85, device = "svg")
print(reports)
# The text beside the figure says that labels meet arrows on the left and that
# the right has no conflicts.
stopifnot(reports$labelled$ok, any(reports$labelled$issues$type == "label_route"),
  reports$coded$ok, nrow(reports$coded$issues) == 0L)

column <- 85
gap <- 12
margin <- 4
header <- 9
heights <- vapply(reports, function(report) report$dimensions[["height"]], numeric(1))
width <- 2 * column + gap + 2 * margin
height <- max(heights) + header + 2 * margin
file <- "pkgdown/assets/views/labels-and-codes.svg"
svglite::svglite(file, width = width / 25.4, height = height / 25.4, bg = "white")
draw <- function(plot, left, height, title) {
  grid.text(title, unit(left + 1, "mm"), unit(1, "npc") - unit(margin, "mm"),
    just = c("left", "top"), gp = gpar(fontsize = 10, fontface = "bold", col = "#1F2A36"))
  pushViewport(viewport(unit(left, "mm"), unit(1, "npc") - unit(margin + header, "mm"),
    unit(column, "mm"), unit(height, "mm"), just = c("left", "top")))
  # The warnings about the labels on the left are the point of the figure.
  suppressWarnings(grid.draw(as_metro_grob(plot)))
  popViewport()
}
draw(labelled, margin, heights[["labelled"]], "Labels at the stations")
draw(coded, margin + column + gap, heights[["coded"]], "codes = TRUE")
grid.lines(unit(margin + column + gap / 2, "mm"), unit(c(margin, height - margin), "mm"),
  gp = gpar(col = "#E3E8EE", lwd = 1))
invisible(dev.off())
# The repository holds LF line endings.
svg <- readLines(file, encoding = "UTF-8")
con <- file(file, "wb")
writeLines(svg, con, useBytes = TRUE)
close(con)
