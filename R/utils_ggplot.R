# Graphs with ggplot2 ======================================================
# The graphs of BEATOX are built with ggplot2 (heatmap and correlation
# matrix: ggplot2 + ggdendro; star plots: fmsb; figures of several
# panels: patchwork).
#
# A graph function returns beatox_plot(plot, hover):
#   - plot  : the ggplot object;
#   - hover : data frame (x, y, label, key) of the points whose name is
#             shown in a tooltip when the mouse is over them (key: well
#             removed by the context menu of the calibration plots).
# When the graph is rendered on screen (hover_capture(), inside
# renderPlot), the object is returned so that Shiny prints it and maps
# the mouse positions to the coordinates of the data. Anywhere else (PNG,
# TIFF, SVG, PDF and Excel exports), the graph is printed at once on the
# current device. Inside build_only(), the object is returned without
# being printed (figures of several panels).

# Conversion of the sizes of the graph editor (multipliers of the base
# text size, as for the cex of base graphics) into ggplot2 units.
GG_PT <- 12
gg_text <- function(cex, scale = 1) cex * GG_PT * scale            # theme text (pt)
gg_geom_text <- function(cex, scale = 1) cex * GG_PT * scale / ggplot2::.pt  # geom_text (mm)
gg_lw <- function(lwd, scale = 1) lwd * 0.45 * scale                 # line widths
gg_point <- function(cex, scale = 1) cex * 2.6 * scale                # point sizes

beatox_plot <- function(plot, hover = NULL) {
  out <- structure(list(plot = plot, hover = hover), class = "beatox_plot")
  if (isTRUE(HOVER_ENV$active) || isTRUE(HOVER_ENV$build_only)) return(out)
  print(plot)
  invisible(out)
}

print.beatox_plot <- function(x, ...) {
  print(x$plot)
  invisible(x)
}

# Evaluates a graph function without printing the graph.
build_only <- function(expr) {
  old <- HOVER_ENV$build_only
  HOVER_ENV$build_only <- TRUE
  on.exit(HOVER_ENV$build_only <- old)
  force(expr)
}

# Points of the tooltips of a ggplot graph.
hover_df <- function(x, y, label, key = NA_character_) {
  n <- max(length(x), length(y))
  if (n == 0) return(NULL)
  d <- data.frame(
    x = rep_len(as.numeric(x), n), y = rep_len(as.numeric(y), n),
    label = rep_len(as.character(label), n), key = rep_len(as.character(key), n),
    stringsAsFactors = FALSE
  )
  d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
}

# ggplot2 theme from the appearance of the graph editor
# (graph_style_complete()). scale: factor applied to all the sizes
# (figures of several panels exported at their final size).
beatox_theme <- function(style = list(), scale = 1) {
  st <- graph_style_complete(style)
  f <- scale
  et <- ggplot2::element_text
  el <- ggplot2::element_line
  er <- ggplot2::element_rect
  eb <- ggplot2::element_blank
  base <- switch(
    st$theme,
    classic = ggplot2::theme_classic(base_family = st$font),
    minimal = ggplot2::theme_minimal(base_family = st$font),
    ggplot2::theme_bw(base_family = st$font)
  )
  angle <- st$x_angle
  axis_text <- gg_text(st$size_axis_text, f)
  th <- base + ggplot2::theme(
    text = et(family = st$font, colour = st$col_axis_text),
    plot.title = et(size = gg_text(st$size_title, f), colour = st$col_title, hjust = 0.5,
                    face = if (isTRUE(st$bold_title)) "bold" else "plain", margin = ggplot2::margin(b = 4 * f)),
    plot.subtitle = et(size = gg_text(st$size_subtitle, f), colour = st$col_subtitle, hjust = 0.5,
                       margin = ggplot2::margin(b = 6 * f)),
    axis.title = et(size = gg_text(st$size_axis_title, f), colour = st$col_axis_title),
    axis.title.x = et(margin = ggplot2::margin(t = 4 * f + st$x_title_gap * axis_text * 0.6)),
    axis.title.y = et(margin = ggplot2::margin(r = 4 * f + st$y_title_gap * axis_text * 0.6)),
    axis.text = et(size = axis_text, colour = st$col_axis_text),
    axis.text.x = et(
      angle = angle,
      hjust = if (angle == 0) 0.5 else 1,
      vjust = if (angle == 90) 0.5 else 1,
      margin = ggplot2::margin(t = 3 * f)
    ),
    axis.ticks = el(colour = st$col_axis, linewidth = gg_lw(st$axis_lwd, f)),
    axis.ticks.length = grid::unit(0.22 * f, "cm"),
    panel.background = er(fill = st$bg, colour = NA),
    plot.background = er(fill = st$bg, colour = NA),
    legend.position = if (st$legend_pos == "none") "none" else st$legend_pos,
    legend.title = et(size = gg_text(st$size_legend_title, f), colour = st$col_legend_title),
    legend.text = et(size = gg_text(st$size_legend * 0.9, f), colour = st$col_axis_text),
    legend.background = er(fill = NA, colour = NA),
    legend.key = er(fill = NA, colour = NA),
    plot.margin = ggplot2::margin(8 * f, 12 * f, 8 * f, 8 * f)
  )
  th <- th + switch(
    st$theme,
    frame = ggplot2::theme(
      panel.grid = eb(),
      panel.border = er(colour = st$col_axis, fill = NA, linewidth = gg_lw(st$axis_lwd, f))
    ),
    classic = ggplot2::theme(
      panel.grid = eb(),
      axis.line = el(colour = st$col_axis, linewidth = gg_lw(st$axis_lwd, f))
    ),
    bw = ggplot2::theme(
      panel.grid.major = el(colour = st$col_grid, linewidth = gg_lw(1, f)),
      panel.grid.minor = eb(),
      panel.border = er(colour = st$col_axis, fill = NA, linewidth = gg_lw(st$axis_lwd, f))
    ),
    minimal = ggplot2::theme(
      panel.grid.major = el(colour = st$col_grid, linewidth = gg_lw(1, f)),
      panel.grid.minor = eb(),
      axis.ticks = eb()
    )
  )
  th
}

# Theme of the graphs without editor (calibration curves, kinetics,
# diagnostics): default appearance.
beatox_theme_default <- function() beatox_theme(list())

# Text of a title for labs(): NULL when empty (no room taken).
gg_title <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(trimws(x[1]))) NULL else x[1]

# Scales of the colors of the groups (fill: light colors; colour: dark
# colors), merged into one legend.
gg_group_scales <- function(levs, st) {
  pal <- stats_cols(levs, st$colours)
  list(
    ggplot2::scale_fill_manual(values = stats::setNames(pal$fill, levs), limits = levs, name = st$legend_title, drop = FALSE),
    ggplot2::scale_colour_manual(values = stats::setNames(pal$dark, levs), limits = levs, name = st$legend_title, drop = FALSE)
  )
}

# Legend (text in the corner of a graph) of the regression results.
gg_corner_text <- function(text, corner = "topleft", size = PLOT_TEXT[["legend"]]) {
  x <- if (grepl("left", corner)) -Inf else Inf
  y <- if (grepl("top", corner)) Inf else -Inf
  ggplot2::annotate(
    "text", x = x, y = y, label = text,
    hjust = if (grepl("left", corner)) -0.05 else 1.05,
    vjust = if (grepl("top", corner)) 1.3 else -0.4,
    size = gg_geom_text(size), lineheight = 1.1
  )
}


## Download of a figure ------------------------------------------------------
# One button under each figure of the application, with a drop-down menu
# to choose the format (PNG, TIFF, SVG, PDF) and the resolution.

FIGURE_FORMATS <- c("PNG" = "png", "TIFF" = "tiff", "SVG (vector)" = "svg", "PDF (vector)" = "pdf")
FIGURE_DPI <- c("150 DPI (screen)" = 150, "300 DPI (publication)" = 300, "600 DPI (high resolution)" = 600)

#   id : id of the download button; the format and resolution inputs are
#        <id>_format and <id>_dpi
# One visible line (format, resolution, button): no drop-down menu, so that
# the download button is always active.
figure_download_ui <- function(id, label = "Download the figure") {
  div(
    class = "figure-download",
    div(class = "figure-download-field",
        selectInput(paste0(id, "_format"), "Format", choices = FIGURE_FORMATS, selected = "png", width = "150px")),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'png' || input['%s'] == 'tiff'", paste0(id, "_format"), paste0(id, "_format")),
      class = "figure-download-field",
      selectInput(paste0(id, "_dpi"), "Resolution", choices = FIGURE_DPI, selected = 300, width = "210px")
    ),
    div(class = "figure-download-field", downloadButton(id, label))
  )
}

# Opens the graphics device of a format (ragg for PNG / TIFF when
# installed: faster). Size in inches.
figure_device <- function(file, format = "png", width = 10, height = 8, dpi = 300) {
  ragg <- requireNamespace("ragg", quietly = TRUE)
  switch(
    format,
    svg = grDevices::svg(file, width = width, height = height),
    pdf = grDevices::pdf(file, width = width, height = height),
    tiff = if (ragg) {
      ragg::agg_tiff(file, width = width, height = height, units = "in", res = dpi, compression = "lzw")
    } else {
      grDevices::tiff(file, width = width, height = height, units = "in", res = dpi, compression = "lzw")
    },
    if (ragg) {
      ragg::agg_png(file, width = width, height = height, units = "in", res = dpi)
    } else {
      grDevices::png(file, width = width, height = height, units = "in", res = dpi)
    }
  )
}

#   draw      : function drawing the figure on the current device (graph
#               functions print their ggplot when not rendered on screen)
#   file_stem : beginning of the file name (function or text)
#   width, height : size of the figure in inches (numbers or functions)
figure_download_server <- function(input, output, id, draw, file_stem, width = 10, height = 8) {
  val <- function(x) if (is.function(x)) x() else x
  fmt <- function() {
    f <- input[[paste0(id, "_format")]]
    if (is.null(f) || !f %in% FIGURE_FORMATS) "png" else f
  }
  output[[id]] <- downloadHandler(
    filename = function() {
      paste0(gsub("[^A-Za-z0-9_.-]+", "_", val(file_stem)), "_", Sys.Date(), ".", if (fmt() == "tiff") "tif" else fmt())
    },
    content = function(file) {
      dpi <- suppressWarnings(as.numeric(input[[paste0(id, "_dpi")]]))
      if (length(dpi) == 0 || is.na(dpi)) dpi <- 300
      figure_device(file, fmt(), val(width), val(height), dpi)
      tryCatch(draw(), finally = grDevices::dev.off())
    }
  )
  # active even when the graph is in a hidden section or tab
  outputOptions(output, id, suspendWhenHidden = FALSE)
}
