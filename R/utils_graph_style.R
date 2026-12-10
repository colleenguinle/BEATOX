# Graph editor ==============================================================
# Collapsible menu ("Edit the graph") to adjust the appearance of the
# graphs of the statistical modules, in the spirit of the themes of
# ggplot2: titles, sizes and colors of each type of text, colors of the
# groups, legend, theme (frame, grid, background), axes (line width,
# angle of the group names, distance of the axis titles), points, bars
# and boxes, font family.
#
#   graph_style_ui(prefix)      : the menu (inputs <prefix>style_...)
#   graph_style_server(...)     : list(style = reactive(list), colours =
#                                 reactive(stats_condition_colours()))
#   graph_style_complete(style) : style with the default values filled in
#   graph_draw_legend(...)      : legend of the groups (base graphics)
#
# The titles of the graph (title, subtitle, axis titles) are entered in
# the same menu but stored by each module for each variable.

GRAPH_LEGEND_POSITIONS <- c(
  "No legend" = "none",
  "Right" = "right",
  "Left" = "left",
  "Top" = "top",
  "Bottom" = "bottom"
)

GRAPH_THEMES <- c(
  "Frame (default)" = "frame",
  "Classic (axis lines only)" = "classic",
  "Black and white (frame + grid)" = "bw",
  "Minimal (grid, no frame)" = "minimal"
)

GRAPH_X_ANGLES <- c("Horizontal" = "0", "Oblique (45\u00b0)" = "45", "Vertical (90\u00b0)" = "90")

GRAPH_SHAPES <- c("Circle" = "21", "Square" = "22", "Diamond" = "23", "Triangle" = "24")

GRAPH_FONTS <- c("Sans serif (Arial)" = "sans", "Serif (Times)" = "serif", "Monospace" = "mono")

GRAPH_NUMERIC <- c(
  "size_title", "size_subtitle", "size_axis_title", "size_axis_text", "size_annot", "size_points",
  "size_legend", "size_mean", "size_values", "size_stars", "size_legend_title", "axis_lwd", "line_lwd", "box_width", "x_title_gap", "y_title_gap",
  "jitter", "point_alpha", "cell_width", "cell_height", "cell_digits", "cell_border_lwd",
  "dendro_row_size", "dendro_col_size", "dendro_lwd", "arrow_lwd"
)

# Settings that can be 0 (0 = automatic, none or hidden).
GRAPH_ZERO_OK <- c("jitter", "x_title_gap", "y_title_gap", "cell_width", "cell_height", "cell_digits",
                   "cell_border_lwd", "dendro_row_size", "dendro_col_size")

GRAPH_COLOURS <- c("col_title", "col_subtitle", "col_axis_title", "col_axis_text", "col_annot", "col_axis", "bg", "col_grid",
                   "col_values", "col_legend_title", "col_cell_border", "col_dendro", "col_arrows", "col_circle")

# Default appearance (same sizes as the other graphs of the application).
graph_style_defaults <- function() {
  list(
    size_title = PLOT_TEXT[["main"]],
    size_subtitle = PLOT_TEXT[["note"]],
    size_axis_title = PLOT_TEXT[["lab"]],
    size_axis_text = PLOT_TEXT[["names"]],
    size_annot = 1.8,
    size_values = 1.3,
    size_stars = 2,
    size_legend = 1.4,
    size_legend_title = 1.5,
    col_values = "#000000",
    col_legend_title = "#000000",
    key_title = "z-score",
    bold_title = TRUE,
    col_title = "#000000",
    col_subtitle = "#000000",
    col_axis_title = "#000000",
    col_axis_text = "#000000",
    col_annot = "#000000",
    col_axis = "#000000",
    legend_pos = "bottom",
    group_legend_pos = "none",
    group_legend_title = "Group",
    group_band = FALSE,
    legend_title = "Group",
    theme = "frame",
    bg = "#FFFFFF",
    col_grid = "#E3E3E3",
    axis_lwd = 2,
    x_angle = 0,
    x_title_gap = 0.8,
    y_title_gap = 1,
    y_zero = TRUE,
    font = "sans",
    point_shape = 21,
    size_points = 1.5,
    point_alpha = 0.75,
    jitter = 0.12,
    size_mean = 3,
    line_lwd = 3.5,
    box_width = 0.6,
    cell_width = 0,
    cell_height = 0,
    cell_digits = 1,
    col_cell_border = "#FFFFFF",
    cell_border_lwd = 0.5,
    dendro_row_size = 2.5,
    dendro_col_size = 2.5,
    dendro_lwd = 1.2,
    col_dendro = "#000000",
    col_arrows = "#000000",
    arrow_lwd = 2,
    col_circle = "#8A8A8A",
    group_order = NULL,
    colours = NULL
  )
}

# Style with the missing or invalid values replaced by the defaults.
graph_style_complete <- function(style = list()) {
  def <- graph_style_defaults()
  if (is.null(style) || length(style) == 0) return(def)
  # older name of the color of the texts: applies to all the texts
  if (!is.null(style$col_text)) {
    for (nm in c("col_subtitle", "col_axis_title", "col_axis_text", "col_annot")) {
      if (is.null(style[[nm]])) style[[nm]] <- style$col_text
    }
  }
  for (nm in names(def)) {
    v <- style[[nm]]
    ok <- !is.null(v) && length(v) > 0
    if (ok && nm %in% GRAPH_NUMERIC) {
      v <- suppressWarnings(as.numeric(v[1]))
      ok <- is.finite(v) && v >= 0 && (v > 0 || nm %in% GRAPH_ZERO_OK)
      if (ok && nm == "point_alpha") v <- min(v, 1)
      if (ok && nm == "cell_digits") v <- min(round(v), 4)
    }
    if (ok && nm %in% GRAPH_COLOURS) {
      v <- stats_parse_hex(v)
      ok <- !is.na(v)
    }
    if (ok && nm == "x_angle") {
      v <- suppressWarnings(as.numeric(v[1]))
      ok <- v %in% c(0, 45, 90)
    }
    if (ok && nm == "point_shape") {
      v <- suppressWarnings(as.integer(v[1]))
      ok <- v %in% 21:25
    }
    if (ok && nm %in% c("legend_pos", "group_legend_pos")) ok <- v %in% GRAPH_LEGEND_POSITIONS
    if (ok && nm == "theme") ok <- v %in% GRAPH_THEMES
    if (ok && nm == "font") ok <- v %in% GRAPH_FONTS
    if (ok && nm %in% c("legend_title", "key_title", "group_legend_title")) ok <- nzchar(trimws(v))
    if (ok && nm %in% c("bold_title", "y_zero", "group_band")) v <- isTRUE(v)
    if (ok && nm == "group_order") v <- as.character(v)
    if (ok) def[[nm]] <- v
  }
  def
}

# Tables shown or exported: the column "Condition" is named "Group"
# (experimental conditions, sites or stations).
group_column_names <- function(df) {
  if (is.data.frame(df)) names(df)[names(df) == "Condition"] <- "Group"
  df
}

# Margins of a graph widened for the legend (right, top or bottom).
graph_legend_margins <- function(mar, levs, style) {
  st <- graph_style_complete(style)
  pos <- st$legend_pos
  if (pos == "right") mar[4] <- mar[4] + 2 + max(nchar(c(levs, st$legend_title))) * 0.55 * st$size_legend
  if (pos == "top") mar[3] <- mar[3] + 2.4 * st$size_legend
  if (pos == "bottom") mar[1] <- mar[1] + 2.4 * st$size_legend
  mar
}

# Legend of the groups (filled symbols in the colors of the graph).
graph_draw_legend <- function(levs, fill, border, style) {
  st <- graph_style_complete(style)
  pos <- st$legend_pos
  if (identical(pos, "none")) return(invisible(NULL))
  args <- list(
    legend = levs, pch = st$point_shape, pt.bg = fill, col = border, pt.cex = 2.2, pt.lwd = 2,
    title = st$legend_title, cex = st$size_legend, bty = "n", text.col = st$col_axis_text
  )
  usr <- par("usr")
  if (pos == "right") {
    do.call(graphics::legend, c(list(x = usr[2] + 0.03 * (usr[2] - usr[1]), y = mean(usr[3:4]),
                                      xjust = 0, yjust = 0.5, xpd = NA), args))
  } else if (pos == "top") {
    do.call(graphics::legend, c(list(x = mean(usr[1:2]), y = graphics::grconvertY(0.995, "nfc", "user"),
                                      xjust = 0.5, yjust = 1, horiz = TRUE, xpd = NA), args))
  } else if (pos == "bottom") {
    do.call(graphics::legend, c(list(x = mean(usr[1:2]), y = graphics::grconvertY(0.005, "nfc", "user"),
                                      xjust = 0.5, yjust = 0, horiz = TRUE, xpd = NA), args))
  }
  invisible(NULL)
}


## Interface ----------------------------------------------------------------
# Each graph shows only the settings that apply to it ('items'). The
# settings are grouped in sections; labels and choices can be adapted to
# the graph ('labels', 'choices').

GRAPH_ITEM_DEFS <- list(
  size_title = list("Text sizes", "num", "Title"),
  size_subtitle = list("Text sizes", "num", "Subtitle"),
  size_axis_title = list("Text sizes", "num", "Axis titles"),
  size_axis_text = list("Text sizes", "num", "Axis labels"),
  size_annot = list("Text sizes", "num", "Letters / stars"),

  bold_title = list("Text sizes", "check", "Bold title"),
  col_title = list("Text colors", "hex", "Title"),
  col_subtitle = list("Text colors", "hex", "Subtitle"),
  col_axis_title = list("Text colors", "hex", "Axis titles"),
  col_axis_text = list("Text colors", "hex", "Axis labels"),
  col_annot = list("Text colors", "hex", "Letters / stars"),

  font = list("Text colors", "select", "Font"),
  palette = list("Colors of the groups", "palette", ""),
  group_band = list("Colors of the groups", "check", "Show the colored band of the groups"),
  order = list("Order of the groups on the X axis", "order", ""),
  theme = list("Theme and axes", "select", "Theme"),
  bg = list("Theme and axes", "hex", "Background"),
  col_grid = list("Theme and axes", "hex", "Grid lines"),
  col_axis = list("Theme and axes", "hex", "Axis lines"),
  axis_lwd = list("Theme and axes", "num", "Axis line width"),
  x_angle = list("Axes", "select", "Angle of the X-axis labels"),
  x_title_gap = list("Axes", "num", "Space above the X-axis title"),
  y_title_gap = list("Axes", "num", "Space beside the Y-axis title"),
  y_zero = list("Axes", "check", "Y axis starting at 0 (positive values)"),
  point_shape = list("Points and lines", "select", "Point shape"),
  size_points = list("Points and lines", "num", "Point size"),
  point_alpha = list("Points and lines", "num", "Point opacity (0-1)"),
  jitter = list("Points and lines", "num", "Horizontal spread of the points"),
  size_mean = list("Points and lines", "num", "Size of the mean"),
  line_lwd = list("Points and lines", "num", "Width of the CI bars"),
  box_width = list("Points and lines", "num", "Width of the boxes"),
  cell_width = list("Cells of the matrix", "num", "Cell width (cm; 0 = automatic)"),
  cell_height = list("Cells of the matrix", "num", "Cell height (cm; 0 = automatic)"),
  size_values = list("Cells of the matrix", "num", "Text size in the cells"),
  size_stars = list("Cells of the matrix", "num", "Size of the stars"),
  col_values = list("Cells of the matrix", "hex", "Text color in the cells"),
  cell_digits = list("Cells of the matrix", "num", "Decimals of the values"),
  col_cell_border = list("Cells of the matrix", "hex", "Border color"),
  cell_border_lwd = list("Cells of the matrix", "num", "Border width (0 = none)"),
  dendro_row_size = list("Dendrograms", "num", "Width of the row dendrogram (cm; 0 = hidden)"),
  dendro_col_size = list("Dendrograms", "num", "Height of the column dendrogram (cm; 0 = hidden)"),
  dendro_lwd = list("Dendrograms", "num", "Line width"),
  col_dendro = list("Dendrograms", "hex", "Line color"),
  col_arrows = list("Arrows and circle", "hex", "Color of the arrows"),
  arrow_lwd = list("Arrows and circle", "num", "Width of the arrows"),
  col_circle = list("Arrows and circle", "hex", "Color of the circle"),
  legend_pos = list("Legend", "select", "Position"),
  group_legend_pos = list("Legend of the groups", "select", "Position"),
  group_legend_title = list("Legend of the groups", "text", "Title"),
  legend_title = list("Legend", "text", "Legend title"),
  key_title = list("Legend", "text", "Title of the color key"),
  size_legend = list("Legend", "num", "Text size"),
  size_legend_title = list("Legend", "num", "Title size"),
  col_legend_title = list("Legend", "hex", "Title color")
)

GRAPH_ITEM_CHOICES <- list(
  font = GRAPH_FONTS, theme = GRAPH_THEMES, x_angle = GRAPH_X_ANGLES,
  point_shape = GRAPH_SHAPES, legend_pos = GRAPH_LEGEND_POSITIONS, group_legend_pos = GRAPH_LEGEND_POSITIONS
)

# Settings of each kind of graph.
GRAPH_ITEMS_GROUPS <- c(
  "size_title", "size_subtitle", "size_axis_title", "size_axis_text", "size_annot", "bold_title",
  "col_title", "col_subtitle", "col_axis_title", "col_axis_text", "col_annot", "font",
  "palette", "order", "theme", "bg", "col_grid", "col_axis", "axis_lwd",
  "x_angle", "x_title_gap", "y_title_gap", "y_zero",
  "point_shape", "size_points", "point_alpha", "jitter", "size_mean", "line_lwd", "box_width",
  "legend_pos", "legend_title", "size_legend", "size_legend_title", "col_legend_title"
)
GRAPH_ITEMS <- GRAPH_ITEMS_GROUPS

# One folded section of the "Edit the graph" menu.
graph_fold <- function(title, ..., open = FALSE) {
  tags$details(class = "graph-style-sub", open = if (isTRUE(open)) NA else NULL,
               tags$summary(title), div(class = "graph-style-sub-body", ...))
}

# "Edit the graph" menu: blue subtitle that shows / hides (hidden by
# default) every setting of the graph.
#   options : sections placed first (graph_fold()), with the display
#             options specific to the graph (type of graph, values shown,
#             dendrograms...). The statistical choices stay above the
#             menu, in the settings of the analysis.
#   extra   : sections added in the middle of the menu, before the
#             appearance settings (e.g., "Cells of the matrix" options),
#             as a named list: name = section of GRAPH_ITEM_DEFS whose
#             first inputs they become.
graph_style_ui <- function(prefix, text_inputs = TRUE, colour_note = NULL,
                           title = "Edit the graph",
                           items = GRAPH_ITEMS_GROUPS, labels = list(), choices = list(), defaults = list(),
                           options = NULL, extra = list()) {
  id <- function(x) paste0(prefix, x)
  # defaults: default values specific to this graph
  def <- utils::modifyList(graph_style_defaults(), defaults)
  tx <- function(x) isTRUE(text_inputs) || x %in% text_inputs
  text_inputs_on <- if (is.character(text_inputs)) length(text_inputs) > 0 else isTRUE(text_inputs)
  # each section of the menu is folded: the user opens only what he wants
  # to change
  fold <- function(title, ...) graph_fold(title, ...)

  item_input <- function(nm) {
    d <- GRAPH_ITEM_DEFS[[nm]]
    lab <- if (!is.null(labels[[nm]])) labels[[nm]] else d[[3]]
    iid <- id(paste0("style_", nm))
    val <- def[[nm]]
    switch(
      d[[2]],
      num = numericInput(iid, lab, value = val, min = 0, step = if (nm %in% c("point_alpha", "jitter", "box_width")) 0.05 else if (nm == "cell_digits") 1 else 0.1),
      hex = textInput(iid, lab, value = val, placeholder = "#RRGGBB"),
      text = textInput(iid, lab, value = val),
      check = div(style = "margin-top: 28px;", checkboxInput(iid, lab, value = isTRUE(val))),
      select = {
        ch <- if (!is.null(choices[[nm]])) choices[[nm]] else GRAPH_ITEM_CHOICES[[nm]]
        selectInput(iid, lab, choices = ch, selected = if (as.character(val) %in% ch) as.character(val) else ch[1])
      }
    )
  }

  sections <- unique(vapply(items, function(nm) GRAPH_ITEM_DEFS[[nm]][[1]], character(1)))
  body <- lapply(sections, function(sec) {
    its <- items[vapply(items, function(nm) GRAPH_ITEM_DEFS[[nm]][[1]] == sec, logical(1))]
    if ("palette" %in% its) {
      others <- setdiff(its, "palette")
      return(fold(
        "Colors of the groups",
        extra[[sec]],
        if (length(others) > 0) fluidRow(lapply(others, function(nm) column(4, item_input(nm)))),
        if (!is.null(colour_note)) p(class = "graph-options-note", colour_note),
        fluidRow(
          column(4, selectInput(id("palette"), "Palette", choices = STATS_COLOUR_PALETTES, selected = "default")),
          column(8, uiOutput(id("palette_preview")))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'custom'", id("palette")),
          p(em("One hexadecimal code per group (e.g., #1B9E77). An empty or invalid code keeps the default color.")),
          uiOutput(id("custom_colour_inputs"))
        )
      ))
    }
    if (identical(its, "order")) {
      return(fold(
        "Order of the groups on the X axis",
        p(class = "graph-options-note", "Change the positions (1 = left), then click outside the table."),
        div(class = "input-third", rHandsontableOutput(id("group_order")))
      ))
    }
    cols <- lapply(its, function(nm) column(2, item_input(nm)))
    rows <- split(cols, ceiling(seq_along(cols) / 6))
    fold(sec, extra[[sec]], lapply(rows, function(r) do.call(fluidRow, r)))
  })
  # sections of 'extra' with no setting of their own
  only_extra <- setdiff(names(extra), sections)

  tagList(
    h3(title, class = "section-toggle section-hidden graph-edit-title"),
    div(
      style = "display: none;",
      class = "graph-style graph-style-body",
      options,
      lapply(only_extra, function(sec) fold(sec, extra[[sec]])),
      if (text_inputs_on) {
        fold(
          if (isTRUE(text_inputs)) "Titles (kept for each variable; leave empty to use the default text)"
          else "Title (leave empty to use the default text)",
          fluidRow(
            if (tx("title")) column(3, textInput(id("title"), "Graph title", value = "", placeholder = "Default text")),
            if (tx("subtitle")) column(3, textInput(id("subtitle"), "Graph subtitle", value = "", placeholder = "Default: result of the test")),
            if (tx("x_label")) column(3, textInput(id("x_label"), "X-axis title", value = "", placeholder = "Default text")),
            if (tx("y_label")) column(3, textInput(id("y_label"), "Y-axis title", value = "", placeholder = "Default text"))
          )
        )
      },
      body,
      actionButton(id("style_reset"), "Reset the appearance", class = "btn-undo btn-sm")
    )
  )
}


## Server -------------------------------------------------------------------

#   conditions : reactive with the groups of the imported table
#   defaults   : default values specific to this graph (same as in
#                graph_style_ui), restored by the reset button
graph_style_server <- function(input, output, session, prefix, conditions, defaults = list()) {
  id <- function(x) paste0(prefix, x)

  colours <- reactive({
    conds <- conditions()
    palette <- input[[id("palette")]]
    if (is.null(palette)) palette <- "default"
    custom <- NULL
    if (identical(palette, "custom") && length(conds) > 0) {
      custom <- vapply(seq_along(conds), function(i) {
        x <- input[[paste0(id("col_"), i)]]
        if (is.null(x)) NA_character_ else as.character(x)
      }, character(1))
      names(custom) <- conds
    }
    stats_condition_colours(conds, palette, custom)
  })

  output[[id("custom_colour_inputs")]] <- renderUI({
    conds <- conditions()
    if (length(conds) == 0) return(p(em("Import a data table first.")))
    start <- stats_condition_colours(conds, "default")$fill
    fluidRow(lapply(seq_along(conds), function(i) {
      cid <- paste0(id("col_"), i)
      current <- isolate(input[[cid]])
      column(3, textInput(cid, conds[i], value = if (is.null(current)) unname(start[i]) else current,
                          placeholder = "#RRGGBB"))
    }))
  })

  output[[id("palette_preview")]] <- renderUI({
    col <- colours()
    conds <- names(col$fill)
    if (length(conds) == 0) return(NULL)
    tagList(
      div(style = "margin-top: 28px;", lapply(conds, function(cn) {
        span(
          style = "display: inline-block; margin: 2px 10px 2px 0; white-space: nowrap;",
          span(style = paste0(
            "display: inline-block; width: 18px; height: 18px; vertical-align: middle; ",
            "border-radius: 50%; margin-right: 4px; background-color: ", col$fill[[cn]],
            "; border: 3px solid ", col$dark[[cn]], ";"
          )),
          cn
        )
      })),
      if (length(col$invalid) > 0) {
        p(class = "warning-text", "Invalid code for: ", paste(col$invalid, collapse = ", "), span(".", .noWS = "before"))
      }
    )
  })

  # Order of the groups on the X axis (table Group / Position)
  group_order <- reactiveVal(NULL)
  order_tick <- reactiveVal(0)

  observeEvent(conditions(), {
    conds <- conditions()
    old <- isolate(group_order())
    keep <- if (is.null(old)) character(0) else old[old %in% conds]
    group_order(c(keep, setdiff(conds, keep)))
    order_tick(isolate(order_tick()) + 1)
  })

  output[[id("group_order")]] <- renderRHandsontable({
    order_tick()
    ord <- isolate(group_order())
    req(length(ord) > 0)
    df <- data.frame(Group = ord, Position = seq_along(ord), stringsAsFactors = FALSE)
    rhandsontable(df, rowHeaders = NULL, height = min(400, 40 + 24 * (nrow(df) + 1))) |>
      hot_table(stretchH = "all") |>
      hot_col("Group", readOnly = TRUE) |>
      hot_col("Position", type = "numeric", format = "0")
  })

  observeEvent(input[[id("group_order")]], {
    df <- hot_to_r(input[[id("group_order")]])
    ord <- group_order()
    if (is.null(df) || nrow(df) != length(ord) || !setequal(as.character(df$Group), ord)) return()
    pos <- suppressWarnings(as.numeric(df$Position))
    pos[is.na(pos)] <- Inf
    new <- as.character(df$Group)[order(pos, seq_along(pos))]
    if (!identical(new, ord)) {
      group_order(new)
      order_tick(isolate(order_tick()) + 1)
    }
  })

  style_inputs <- c(
    GRAPH_NUMERIC, GRAPH_COLOURS, "bold_title", "legend_pos", "legend_title", "theme",
    "x_angle", "y_zero", "font", "point_shape", "key_title", "group_legend_pos", "group_band",
    "group_legend_title"
  )

  style <- reactive({
    s <- lapply(style_inputs, function(nm) input[[id(paste0("style_", nm))]])
    names(s) <- style_inputs
    s <- s[!vapply(s, is.null, logical(1))]
    s$colours <- colours()
    s$group_order <- group_order()
    graph_style_complete(s)
  })

  observeEvent(input[[id("style_reset")]], {
    def <- utils::modifyList(graph_style_defaults(), defaults)
    for (nm in GRAPH_NUMERIC) updateNumericInput(session, id(paste0("style_", nm)), value = def[[nm]])
    for (nm in c(GRAPH_COLOURS, "legend_title", "key_title", "group_legend_title")) updateTextInput(session, id(paste0("style_", nm)), value = def[[nm]])
    updateCheckboxInput(session, id("style_bold_title"), value = TRUE)
    updateCheckboxInput(session, id("style_y_zero"), value = TRUE)
    updateSelectInput(session, id("style_legend_pos"), selected = def$legend_pos)
    updateSelectInput(session, id("style_group_legend_pos"), selected = def$group_legend_pos)
    updateCheckboxInput(session, id("style_group_band"), value = isTRUE(def$group_band))
    updateSelectInput(session, id("style_theme"), selected = def$theme)
    updateSelectInput(session, id("style_x_angle"), selected = as.character(def$x_angle))
    updateSelectInput(session, id("style_font"), selected = def$font)
    updateSelectInput(session, id("style_point_shape"), selected = "21")
    updateSelectInput(session, id("palette"), selected = "default")
    group_order(conditions())
    order_tick(isolate(order_tick()) + 1)
  })

  list(style = style, colours = colours)
}

# Sentence of the export tabs: choice of the folder and of the file name.
download_location_note <- function() {
  p(class = "graph-options-note",
    "To choose the folder and the name of each downloaded file, enable the option ",
    em("'Ask where to save each file before downloading'"),
    " in the settings of your web browser (Chrome, Edge, Firefox): a 'Save as' window then ",
    "opens at each download, with the default name of the file ready to be changed.")
}

graph_style_css <- "
  .graph-style summary {
    font-weight: 600;
  }

  .graph-style-body .form-group {
    margin-bottom: 6px;
  }

  div.graph-style-body {
    margin: 0 0 14px 0;
    padding: 2px 14px 10px 14px;
    border-left: 3px solid #d6dde6;
  }

  details.graph-style-sub {
    border-bottom: 1px solid #d6dde6;
    margin: 0;
  }

  details.graph-style-sub > summary {
    font-weight: 700;
    color: #2e5c8a;
    padding: 5px 0;
    cursor: pointer;
  }

  .graph-style-sub-body {
    padding: 4px 0 8px 0;
  }

  .graph-style-section {
    font-weight: 700;
    color: #2e5c8a;
    margin: 8px 0 2px 0;
    border-bottom: 1px solid #d6dde6;
  }

  .data-used {
    background-color: #eef4fa;
    border-left: 4px solid #2e5c8a;
    padding: 6px 10px;
    margin: 6px 0 10px 0;
  }

  a.table-toggle {
    display: inline-block;
    margin: 4px 0 8px 0;
    font-weight: 600;
    color: #2e5c8a;
  }

  .input-third {
    width: 33.3%;
    min-width: 260px;
  }

  .input-third .shiny-input-container:not(.shiny-input-container-inline) {
    width: 100%;
  }

  .settings-shift {
    padding-left: 30px;
  }

  h2.section-toggle, h3.section-toggle {
    cursor: pointer;
  }

  h3.section-toggle::after {
    content: '  \\25BE hide';
    font-size: 0.6em;
    font-weight: 400;
    color: #5a6b7d;
  }

  h3.section-toggle.section-hidden::after {
    content: '  \\25B8 show';
  }

  h2.section-toggle::after {
    content: '  \\25BE hide';
    font-size: 0.55em;
    font-weight: 400;
    color: #5a6b7d;
  }

  h2.section-toggle.section-hidden::after {
    content: '  \\25B8 show';
  }
"

# Headings h2.section-toggle hide or show the element that follows them
# (shown by default).
section_toggle_js <- "
(function() {
  // folded sections (details): resize the tables and plots they contain
  document.addEventListener('toggle', function(e) {
    var d = e.target;
    if (!d || d.tagName !== 'DETAILS' || !d.open || !window.jQuery) return;
    jQuery(d).trigger('shown');
    jQuery(window).trigger('resize');
  }, true);
  document.addEventListener('click', function(e) {
    var h = e.target && e.target.closest ? e.target.closest('h2.section-toggle, h3.section-toggle') : null;
    if (!h) return;
    var next = h.nextElementSibling;
    if (!next) return;
    var hidden = h.classList.toggle('section-hidden');
    next.style.display = hidden ? 'none' : '';
    if (!hidden && window.jQuery) {
      jQuery(next).trigger('shown');
      jQuery(window).trigger('resize');
    }
  });

  // Every table of results (DT) is hidden by default, with a link to
  // show it.
  function wrapTables() {
    document.querySelectorAll('.datatables.html-widget-output').forEach(function(el) {
      if (el.dataset.toggleReady) return;
      el.dataset.toggleReady = '1';
      var a = document.createElement('a');
      a.href = '#';
      a.className = 'table-toggle';
      // tables inside .table-open are shown by default (summaries)
      var open = !!(el.closest && el.closest('.table-open'));
      a.textContent = open ? '\u25BE Hide the table' : '\u25B8 Show the table';
      el.parentNode.insertBefore(a, el);
      if (!open) el.style.display = 'none';
      a.addEventListener('click', function(e) {
        e.preventDefault();
        var hidden = el.style.display === 'none';
        el.style.display = hidden ? '' : 'none';
        a.textContent = hidden ? '\u25BE Hide the table' : '\u25B8 Show the table';
        if (hidden && window.jQuery) {
          jQuery(el).trigger('shown');
          jQuery(window).trigger('resize');
          jQuery(el).find('table.dataTable').each(function() {
            try { jQuery(this).DataTable().columns.adjust(); } catch (err) {}
          });
        }
      });
    });
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', wrapTables);
  } else {
    wrapTables();
  }
  if (window.jQuery) {
    jQuery(document).on('shiny:connected shiny:value', function() { setTimeout(wrapTables, 0); });
  }
})();
"
