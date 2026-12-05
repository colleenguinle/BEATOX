# Draws man/figures/README-workflow.png (workflow diagram of the README).
# Usage: Rscript data-raw/README-workflow.R man/figures/README-workflow.png
library(ggplot2)
navy <- "#1e3a5f"; teal <- "#2e7d9a"; green <- "#2a9d8f"; grey <- "#5a6b7d"
# columns: x center, width
cols <- data.frame(x = c(1, 3.05, 5.1, 7.15, 9.2), w = 1.75)
box <- function(x, y, h, fill, title, lines, w = 1.75, txtcol = "white") {
  list(
    annotate("rect", xmin = x - w/2, xmax = x + w/2, ymin = y - h/2, ymax = y + h/2,
             fill = fill, colour = NA),
    if (length(lines)) annotate("text", x = x, y = y + h/2 - 0.17, label = title, colour = txtcol,
             fontface = "bold", size = 3.15, vjust = 1, lineheight = 0.95)
    else annotate("text", x = x, y = y, label = title, colour = txtcol,
             fontface = "bold", size = 3.15, vjust = 0.5, lineheight = 0.95),
    if (length(lines)) annotate("text", x = x, y = y + h/2 - 0.62, label = paste(lines, collapse = "\n"),
                                colour = txtcol, size = 2.75, vjust = 1, lineheight = 1.05)
  )
}
arrow_ <- function(x1, x2, y = 2) annotate("segment", x = x1, xend = x2, y = y, yend = y,
  colour = grey, linewidth = 0.9, arrow = grid::arrow(length = grid::unit(0.22, "cm"), type = "closed"))
hdr <- function(x, lab) annotate("text", x = x, y = 3.78, label = lab, colour = navy, fontface = "bold", size = 4.2)
p <- ggplot() + xlim(-0.05, 10.25) + ylim(0.3, 3.95) + theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA)) +
  hdr(1, "1. Raw data") + hdr(3.05, "2. Assay modules") + hdr(5.1, "3. Data table") +
  hdr(7.15, "4. Statistics") + hdr(9.2, "5. Outputs") +
  box(1, 2.55, 1.15, "#e8eef5", "Microplate reader", c("96-well exports", "end-point or kinetic"), txtcol = navy) +
  box(1, 1.25, 1.15, "#e8eef5", "Spectrophotometer", c("cuvette kinetics", "(CAT activity)"), txtcol = navy) +
  box(3.05, 1.9, 2.45, navy, "Proteins  CAT  SOD\nGST  AChE  LOOH",
      c("", "plate layouts", "calibration curves", "kinetic regressions", "quality control", "normalization", "to proteins")) +
  box(5.1, 1.9, 2.45, teal, "One row per\nindividual",
      c("", "Sample", "Group", "Tank (optional)", "one column", "per variable")) +
  box(7.15, 2.85, 0.75, green, "Univariate tests", character(0)) +
  box(7.15, 1.95, 0.75, green, "Statistical models", character(0)) +
  box(7.15, 0.98, 1.05, green, "Multivariate\nanalyses", c("PCA, heatmap,", "PERMANOVA, IBR-T")) +
  box(9.2, 2.85, 0.75, "#e8eef5", "Editable figures\nand panels", character(0), txtcol = navy) +
  box(9.2, 1.95, 0.75, "#e8eef5", "Excel exports\n(every step)", character(0), txtcol = navy) +
  box(9.2, 1.05, 0.75, "#e8eef5", "R script of\nthe analysis", character(0), txtcol = navy) +
  arrow_(1.9, 2.15, 2.55) + arrow_(1.9, 2.15, 1.25) + arrow_(3.95, 4.2, 1.9) + arrow_(6.0, 6.25, 1.9) + arrow_(8.05, 8.3, 1.9)
ggsave(commandArgs(TRUE)[1], p, width = 8.2, height = 3.1, dpi = 220, bg = "white")
