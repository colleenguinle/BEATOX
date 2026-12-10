# Figure composer ===========================================================
# Combines the graphs of several variables into one figure
# (panels arranged in rows, with letters A, B, C...), ready for a
# publication, and exports it at any time (PNG, TIFF or SVG).
#
#   figure_composer_ui(prefix)      : tab content (inputs <prefix>fig_...)
#   figure_composer_server(...)     : layout table, preview and downloads
#   figure_compose(...)             : the figure (patchwork)
#
# The layout table gives, for each graph, whether it is included, its row
# and its position in the row, and its titles. The figure has its own
# appearance (menu "Edit the graph"), independent of the
# graphs of the other tabs. The Y axis can be common to the graphs of a
# row, or to all the graphs.
#
# The panels are drawn on a "virtual" page of FIG_PANEL_WIDTH x
# FIG_PANEL_HEIGHT inches per panel (the size of the single graphs
# exported by the modules), then the figure is resized to the width
# asked: the texts keep the proportions of the single graphs.

# Default appearance of the figure: no legend (the groups are on the X
# axis); when a legend is chosen, it is shown once for the whole figure.
FIG_STYLE_DEFAULTS <- list(legend_pos = "none")

FIG_PANEL_WIDTH <- 10
FIG_PANEL_HEIGHT <- 8

FIG_LETTER_STYLES <- c("A" = "A", "(A)" = "(A)", "a" = "a", "(a)" = "(a)")

FIG_Y_SCALES <- c(
  "Independent for each graph" = "free",
  "Common to the graphs of a row" = "row",
  "Common to all the graphs" = "all"
)

# Letter of panel i in the chosen style.
figure_letter <- function(i, style = "A") {
  l <- if (style %in% c("a", "(a)")) letters[i] else LETTERS[i]
  if (startsWith(style, "(")) paste0("(", l, ")") else l
}

# Number of rows of a grid with ncol columns.
figure_nrow <- function(n, ncol) max(1L, as.integer(ceiling(n / max(1L, ncol))))

FIG_TEXT_COLUMNS <- c("Title", "Subtitle", "X-axis title", "Y-axis title")

# Default layout table: all the graphs, 'per_row' graphs per row, the
# titles filled with the default texts ('texts': data frame with one row
# per graph and the columns FIG_TEXT_COLUMNS; NULL: empty titles).
figure_default_layout <- function(responses, per_row = 3, texts = NULL) {
  n <- length(responses)
  per_row <- max(1L, as.integer(per_row))
  out <- data.frame(
    Graph = names(responses),
    Include = rep(TRUE, n),
    Row = as.integer(ceiling(seq_len(n) / per_row)),
    Position = as.integer((seq_len(n) - 1) %% per_row + 1),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  for (col in FIG_TEXT_COLUMNS) out[[col]] <- if (is.null(texts)) rep("", n) else as.character(texts[[col]])
  out
}

# Default texts of the graphs (title, subtitle, axis titles).
figure_default_texts <- function(specs) {
  data.frame(
    Title = vapply(specs, function(s) as.character(s$title), character(1)),
    Subtitle = vapply(specs, function(s) as.character(s$subtitle), character(1)),
    `X-axis title` = vapply(specs, function(s) as.character(s$x_label), character(1)),
    `Y-axis title` = vapply(specs, function(s) as.character(s$y_label), character(1)),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Panels of the figure from the layout table: list of rows, each row the
# indices (in the layout table) of its graphs, from left to right.
figure_rows <- function(layout) {
  if (is.null(layout) || nrow(layout) == 0) return(list())
  inc <- which(isTRUE_vec(layout$Include))
  if (length(inc) == 0) return(list())
  row <- suppressWarnings(as.numeric(layout$Row[inc]))
  pos <- suppressWarnings(as.numeric(layout$Position[inc]))
  row[is.na(row)] <- max(c(row, 0), na.rm = TRUE) + 1
  pos[is.na(pos)] <- 999
  o <- order(row, pos, inc)
  inc <- inc[o]
  row <- row[o]
  unname(split(inc, factor(row, levels = unique(row))))
}

isTRUE_vec <- function(x) !is.na(x) & as.logical(x) %in% TRUE

# Grid of the panels: matrix of panel numbers (0 = empty cell). The graphs
# of a row are left-aligned.
figure_cells <- function(rows) {
  if (length(rows) == 0) return(matrix(0L, 1, 1))
  ncol <- max(lengths(rows))
  cells <- matrix(0L, nrow = length(rows), ncol = ncol)
  k <- 0L
  for (r in seq_along(rows)) {
    for (j in seq_along(rows[[r]])) {
      k <- k + 1L
      cells[r, j] <- k
    }
  }
  cells
}

# Scale of the texts, lines and points of the panels: the graphs are
# designed for a width of FIG_PANEL_WIDTH inches; in a figure of width
# 'width_cm' with 'ncol' columns, each panel is narrower and its sizes are
# reduced in proportion.
figure_scale <- function(cells, width_cm) {
  (width_cm / 2.54 / ncol(cells)) / FIG_PANEL_WIDTH
}

#   plots        : list of ggplot objects, one per panel, in the order of
#                  the panels (row by row)
#   cells        : grid of the panels (figure_cells())
#   letter_style : "" (no letters) or one of FIG_LETTER_STYLES
#   letter_size  : size of the letters
#   scale        : figure_scale()
#   legend_pos   : position of the legend, common to all the graphs and
#                  shown once ("none": no legend)
# Returns the patchwork figure (the empty cells are spacers).
figure_compose <- function(plots, cells, letter_style = "A", letter_size = 3, scale = 1, legend_pos = "none") {
  n <- length(plots)
  if (n == 0) return(NULL)
  tag_theme <- ggplot2::theme(plot.tag = ggplot2::element_text(size = gg_text(letter_size, scale), face = "bold"))
  slots <- lapply(as.vector(t(cells)), function(i) {
    if (i == 0) patchwork::plot_spacer() else plots[[i]] + tag_theme
  })
  # one legend for the whole figure (identical legends of the graphs merged)
  pos <- if (is.null(legend_pos) || !legend_pos %in% c("right", "left", "top", "bottom")) "none" else legend_pos
  fig <- patchwork::wrap_plots(slots, ncol = ncol(cells), byrow = TRUE, guides = "collect") &
    ggplot2::theme(legend.position = pos)
  if (!is.null(letter_style) && nzchar(letter_style)) {
    fig <- fig + patchwork::plot_annotation(
      tag_levels = if (letter_style %in% c("a", "(a)")) "a" else "A",
      tag_prefix = if (startsWith(letter_style, "(")) "(" else "",
      tag_suffix = if (startsWith(letter_style, "(")) ")" else ""
    )
  }
  fig
}

# Size of the figure: height from the proportions of the panels, unless a
# height is given (height_cm > 0).
figure_size <- function(cells, width_cm, height_cm = NULL) {
  virtual_w <- ncol(cells) * FIG_PANEL_WIDTH
  virtual_h <- nrow(cells) * FIG_PANEL_HEIGHT
  auto_h <- width_cm * virtual_h / virtual_w
  list(
    ncol = ncol(cells), nrow = nrow(cells),
    virtual_w = virtual_w, virtual_h = virtual_h,
    width_cm = width_cm,
    height_cm = if (!is.null(height_cm) && is.finite(height_cm) && height_cm > 0) height_cm else auto_h
  )
}

# Writes the figure (patchwork) to a file at its final size.
# format: "png", "tiff" or "svg".
figure_write <- function(file, fig, cells, width_cm = 17, dpi = 300, format = "png", height_cm = NULL) {
  sz <- figure_size(cells, width_cm, height_cm)
  width_in <- width_cm / 2.54
  height_in <- sz$height_cm / 2.54
  figure_device(file, format, width_in, height_in, dpi)
  tryCatch(print(fig), finally = grDevices::dev.off())
  invisible(sz)
}


## Interface ----------------------------------------------------------------

figure_composer_ui <- function(prefix) {
  id <- function(x) paste0(prefix, x)
  tagList(
    br(),
    h2("Figure composer"),
    p(
      "Combine the graphs of several variables into one figure. Place each graph ",
      "in the layout table and adjust its appearance in the menu 'Edit the graph' (type of graph, ",
      "layout, texts, colors, legend), then export the figure at any time. The statistical results (letters, stars) ",
      "follow the statistical settings of the module."
    ),
    div(
      class = "formula-box settings-compact",
      fluidRow(column(6, selectizeInput(
        id("fig_variables"), "Variables analyzed", choices = character(0), multiple = TRUE,
        options = list(plugins = list("remove_button"))
      )))
    ),
    graph_style_ui(
      paste0(prefix, "fig_"), text_inputs = FALSE, defaults = FIG_STYLE_DEFAULTS,
      options = tagList(
        graph_fold(
          "Type of graph and values shown", open = TRUE,
          fluidRow(
            column(3, radioButtons(id("fig_type"), "Type of graph",
                                   choices = c("Mean and 95% CI" = "mean_ci", "Boxplot" = "box"), selected = "mean_ci")),
            column(3,
                   checkboxInput(id("fig_show_points"), "Show individual values", value = TRUE),
                   checkboxInput(id("fig_show_stats"), "Show the subtitles (test results)", value = FALSE),
                   checkboxInput(id("fig_hide_x"), "Hide the X-axis titles", value = FALSE)),
            column(3, selectInput(id("fig_y_scale"), "Y-axis scale", choices = FIG_Y_SCALES, selected = "free")),
            column(3, fluidRow(
              column(6, selectInput(id("fig_letters"), "Panel letters", choices = c("None" = "", FIG_LETTER_STYLES), selected = "A")),
              column(6, numericInput(id("fig_letter_size"), "Letter size", value = 3, min = 0.5, max = 8, step = 0.1))
            ))
          ),
          fluidRow(
            column(3, numericInput(id("fig_width"), "Width of the figure (cm)", value = 17, min = 5, max = 60, step = 0.5)),
            column(3, numericInput(id("fig_height"), "Height of the figure (cm; 0 = automatic)", value = 0,
                                   min = 0, max = 80, step = 0.5)),
            column(3, uiOutput(id("fig_size_text")))
          )
        ),
        graph_fold(
          "Layout of the figure",
          p(class = "graph-options-note",
            strong("Include: "), "check the graphs to include in the figure. ",
            strong("Row / Position: "), "place of each graph (row 1 = top, position 1 = left; the graphs of a ",
            "row are left-aligned). ",
            strong("Titles: "), "filled with the default texts (variable name, test result, 'Group'); edit a cell ",
            "to change the text of a graph, or empty it to show no text. The default texts follow the settings ",
            "as long as the cell is not edited."),
          fluidRow(
            column(3, numericInput(id("fig_per_row"), "Graphs per row (to reset the layout)", value = 3, min = 1, max = 6, step = 1)),
            column(3, div(style = "margin-top: 30px;", actionButton(id("fig_reset_layout"), "Reset the layout", class = "btn-undo btn-sm")))
          ),
          rHandsontableOutput(id("fig_layout"))
        )
      )
    ),
    br(),
    div(class = "figure-preview", imageOutput(id("fig_preview"), height = "auto")),
    figure_download_ui(id("fig_dl")),
    download_location_note()
  )
}


## Server -------------------------------------------------------------------

#   responses  : reactive named character vector of the biological
#                responses that can be drawn (values = ids, names = labels)
#   spec_of    : function(id) returning the graph of a response
#                (group_graph_spec())
#   conditions : reactive with the groups (colors of the figure)
#   file_stem  : beginning of the names of the downloaded files
figure_composer_server <- function(input, output, session, prefix, responses, spec_of, conditions,
                                   file_stem = "BEATOX_figure") {
  id <- function(x) paste0(prefix, x)
  # variables of the figure: those chosen in "Variables analyzed" (all by
  # default)
  responses_all <- responses
  observeEvent(responses_all(), {
    ch <- responses_all()
    sel <- isolate(input[[id("fig_variables")]])
    keep <- if (is.null(sel)) unname(ch) else intersect(sel, ch)
    if (length(keep) == 0) keep <- unname(ch)
    updateSelectizeInput(session, id("fig_variables"), choices = ch, selected = keep)
  })
  responses <- reactive({
    ch <- responses_all()
    sel <- input[[id("fig_variables")]]
    if (is.null(sel)) ch else ch[ch %in% sel]
  })
  layout_store <- reactiveVal(NULL)
  layout_tick <- reactiveVal(0)

  fig_style <- graph_style_server(input, output, session, paste0(prefix, "fig_"), conditions,
                                  defaults = FIG_STYLE_DEFAULTS)

  per_row <- function() {
    n <- suppressWarnings(as.integer(isolate(input[[id("fig_per_row")]])))
    if (length(n) == 0 || is.na(n) || n < 1) 3L else min(n, 6L)
  }

  # default texts of the graphs (follow the statistical settings)
  default_texts <- reactive({
    ch <- responses()
    if (length(ch) == 0) return(NULL)
    figure_default_texts(lapply(unname(ch), spec_of))
  })
  texts_store <- reactiveVal(NULL)

  # new responses: default layout, the settings of the graphs kept
  observeEvent(responses(), {
    ch <- responses()
    old <- isolate(layout_store())
    tx <- isolate(default_texts())
    new <- figure_default_layout(ch, per_row(), tx)
    kept <- FALSE
    if (!is.null(old) && nrow(old) > 0) {
      m <- match(new$Graph, old$Graph)
      if (all(!is.na(m)) && nrow(old) == nrow(new)) {
        new <- old[m, , drop = FALSE]
        kept <- TRUE
      }
    }
    # texts of a kept layout: updated by the observer of default_texts()
    if (!kept) texts_store(tx)
    layout_store(new)
    layout_tick(isolate(layout_tick()) + 1)
  })

  # new default texts (e.g., other test): the cells not edited follow
  observeEvent(default_texts(), {
    tx <- default_texts()
    old_tx <- isolate(texts_store())
    lay <- isolate(layout_store())
    texts_store(tx)
    if (is.null(tx) || is.null(old_tx) || is.null(lay) || nrow(old_tx) != nrow(tx) || nrow(lay) != nrow(tx)) return()
    changed <- FALSE
    for (col in FIG_TEXT_COLUMNS) {
      same <- lay[[col]] == old_tx[[col]] & old_tx[[col]] != tx[[col]]
      same[is.na(same)] <- FALSE
      if (any(same)) {
        lay[[col]][same] <- tx[[col]][same]
        changed <- TRUE
      }
    }
    if (changed) {
      layout_store(lay)
      layout_tick(isolate(layout_tick()) + 1)
    }
  }, ignoreInit = TRUE)

  observeEvent(input[[id("fig_reset_layout")]], {
    layout_store(figure_default_layout(responses(), per_row(), default_texts()))
    layout_tick(isolate(layout_tick()) + 1)
  })

  output[[id("fig_layout")]] <- renderRHandsontable({
    layout_tick()
    df <- isolate(layout_store())
    req(df, nrow(df) > 0)
    rhandsontable(df, rowHeaders = NULL, height = min(600, 40 + 24 * (nrow(df) + 1))) |>
      hot_table(stretchH = "all", overflow = "visible") |>
      hot_col("Graph", readOnly = TRUE) |>
      hot_col("Include", type = "checkbox") |>
      hot_col(c("Row", "Position"), type = "numeric", format = "0") |>
      hot_col(c("Title", "Subtitle", "X-axis title", "Y-axis title"), type = "text")
  })

  observeEvent(input[[id("fig_layout")]], {
    df <- hot_to_r(input[[id("fig_layout")]])
    cur <- layout_store()
    if (is.null(df) || is.null(cur) || nrow(df) != nrow(cur) || !identical(as.character(df$Graph), cur$Graph)) return()
    new <- cur
    new$Include <- isTRUE_vec(df$Include)
    new$Row <- suppressWarnings(as.integer(df$Row))
    new$Position <- suppressWarnings(as.integer(df$Position))
    for (col in c("Title", "Subtitle", "X-axis title", "Y-axis title")) {
      v <- as.character(df[[col]])
      v[is.na(v)] <- ""
      new[[col]] <- v
    }
    layout_store(new)
  })

  settings <- reactive({
    num <- function(name, default, min = 0) {
      v <- suppressWarnings(as.numeric(input[[id(name)]]))
      if (length(v) == 0 || is.na(v) || v <= min) default else v
    }
    list(
      layout = layout_store(),
      type = if (identical(input[[id("fig_type")]], "box")) "box" else "mean_ci",
      show_points = !identical(input[[id("fig_show_points")]], FALSE),
      show_stats = isTRUE(input[[id("fig_show_stats")]]),
      show_x_title = !isTRUE(input[[id("fig_hide_x")]]),
      y_scale = if (is.null(input[[id("fig_y_scale")]])) "free" else input[[id("fig_y_scale")]],
      letters = if (is.null(input[[id("fig_letters")]])) "A" else input[[id("fig_letters")]],
      letter_size = num("fig_letter_size", 3),
      width = num("fig_width", 17, 2),
      height = {
        h <- suppressWarnings(as.numeric(input[[id("fig_height")]]))
        if (length(h) == 0 || is.na(h) || h <= 0) NULL else h
      },
      style = fig_style$style()
    )
  })

  # The preview waits until the settings stop changing (typing a size,
  # editing the table...) before drawing the figure again.
  settings_d <- debounce(settings, 1000)

  # Panels: graphs (row by row) and grid; sizes scaled for 'width_cm'
  panels_for <- function(s, width_cm) {
    lay <- s$layout
    ch <- responses()
    rows <- figure_rows(lay)
    if (length(rows) == 0) return(list(fig = NULL, n = 0, cells = matrix(0L, 1, 1)))
    cells <- figure_cells(rows)
    f <- figure_scale(cells, width_cm)
    idx <- unlist(rows)
    specs <- lapply(idx, function(i) spec_of(unname(ch[lay$Graph[i]])))
    lims <- lapply(specs, function(sp) {
      group_graph_draw(sp, s$type, s$show_points, s$style, limits_only = TRUE)
    })
    row_of <- rep(seq_along(rows), lengths(rows))
    common <- function(sel) {
      l <- do.call(rbind, lims[sel])
      c(min(l[, 1]), max(l[, 2]))
    }
    ylims <- switch(
      s$y_scale,
      all = rep(list(common(seq_along(idx))), length(idx)),
      row = lapply(row_of, function(r) common(which(row_of == r))),
      rep(list(NULL), length(idx))
    )
    plots <- lapply(seq_along(idx), function(j) {
      i <- idx[j]
      build_only(group_graph_draw(
        specs[[j]], type = s$type, show_points = s$show_points, style = s$style,
        title = lay$Title[i], subtitle = lay$Subtitle[i],
        x_label = lay$`X-axis title`[i], y_label = lay$`Y-axis title`[i],
        show_subtitle = s$show_stats, show_x_title = s$show_x_title, ylim = ylims[[j]],
        literal_texts = TRUE, scale = f
      ))$plot
    })
    list(fig = figure_compose(plots, cells, s$letters, s$letter_size, f, legend_pos = s$style$legend_pos),
         n = length(plots), cells = cells)
  }

  output[[id("fig_size_text")]] <- renderUI({
    s <- settings_d()
    rows <- figure_rows(s$layout)
    if (length(rows) == 0) return(NULL)
    sz <- figure_size(figure_cells(rows), s$width, s$height)
    p(style = "margin-top: 30px;", em(sprintf("%g x %.1f cm (%d row(s) x %d column(s))", s$width, sz$height_cm, sz$nrow, sz$ncol)))
  })

  output[[id("fig_preview")]] <- renderImage({
    s <- settings_d()
    pn <- panels_for(s, s$width)
    validate(need(pn$n > 0, "Include at least one graph in the layout table (import a data table first)."))
    # preview drawn at the width where it is displayed, times the pixel
    # density of the screen (sharp on high-resolution screens), same
    # proportions as the exported figure
    shown_w <- session$clientData[[paste0("output_", id("fig_preview"), "_width")]]
    ratio <- session$clientData$pixelratio
    if (is.null(shown_w) || !is.finite(shown_w) || shown_w < 300) shown_w <- 1100
    if (is.null(ratio) || !is.finite(ratio) || ratio < 1) ratio <- 1
    px <- min(shown_w * ratio, 4000)
    f <- tempfile(fileext = ".png")
    figure_write(f, pn$fig, pn$cells, width_cm = s$width, dpi = px / (s$width / 2.54), format = "png",
                 height_cm = s$height)
    list(src = f, contentType = "image/png", width = "100%", alt = "Figure preview")
  }, deleteFile = TRUE)

  output[[id("fig_dl")]] <- downloadHandler(
    filename = function() {
      f <- input[[id("fig_dl_format")]]
      if (is.null(f)) f <- "png"
      paste0(file_stem, "_", Sys.Date(), ".", if (f == "tiff") "tif" else f)
    },
    content = function(file) {
      s <- settings()
      pn <- panels_for(s, s$width)
      if (pn$n == 0) showNotification("Include at least one graph.", type = "warning")
      req(pn$n > 0)
      f <- input[[id("fig_dl_format")]]
      dpi <- suppressWarnings(as.numeric(input[[id("fig_dl_dpi")]]))
      figure_write(file, pn$fig, pn$cells, width_cm = s$width, dpi = if (length(dpi) == 0 || is.na(dpi)) 300 else dpi,
                   format = if (is.null(f)) "png" else f, height_cm = s$height)
    }
  )
  outputOptions(output, id("fig_dl"), suspendWhenHidden = FALSE)

  settings
}

figure_composer_css <- "
  .figure-preview img {
    max-width: 100%;
    border: 1px solid #d5dde5;
    background-color: #ffffff;
  }

  .settings-compact {
    padding: 10px 14px 4px 14px;
    margin-top: 8px;
    margin-bottom: 12px;
  }

  .settings-compact .form-group {
    margin-bottom: 6px;
  }

  .settings-compact .radio,
  .settings-compact .checkbox {
    margin-top: 2px;
    margin-bottom: 2px;
  }
"

# The settings box of a module (class settings-below-tabs) is moved just
# below the tab bar of the module.
settings_below_tabs_js <- "
(function() {
  function moveSettings() {
    document.querySelectorAll('.settings-below-tabs').forEach(function(box) {
      if (box.dataset.moved) return;
      var pane = box.closest('.tab-pane');
      if (!pane) return;
      var bar = pane.querySelector('ul.nav');
      if (!bar || !bar.parentNode) return;
      bar.parentNode.insertBefore(box, bar.nextSibling);
      box.dataset.moved = '1';
    });
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', moveSettings);
  } else {
    moveSettings();
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', moveSettings);
})();
"
