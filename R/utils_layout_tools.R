# Plate layouts: tables of tab 01, layouts read in the data files, brush ====
# Shared by the plate modules (Proteins, SOD, GST, AChE, LOOH).
#
# 1. Plate tables of tab 01 (brush, see 3).
# 2. Data files that contain the plate layout (tab 01 can then be
#    skipped): a sheet whose name contains "layout" (any case), such as
#    the sheet "Layout definitions" of the exports of the Thermo
#    Varioskan (SkanIt), which holds the names of the wells written in
#    the software before the measurement or edited in Excel afterwards.
#    The layouts read in the files are written in the plate tables of
#    tab 01 and validated as if they had been entered by hand: the rest
#    of the analysis is unchanged.
# 3. Brush of the plate tables: a name is chosen, then a click on a well
#    or a drag over several wells fills them with this name.


## Reading plate layouts ---------------------------------------------------

# Sheets whose name designates a plate layout (case-insensitive).
LAYOUT_SHEET_PATTERN <- "layout"

# Plate layout (wide format of the plate tables) from a long table
# (Well, SampleID); wells absent from the table are empty.
long_to_plate <- function(long) {
  plate <- create_plate()
  if (is.null(long) || nrow(long) == 0) return(plate)
  for (i in seq_len(nrow(long))) {
    w <- long$Well[i]
    r <- substr(w, 1, 1)
    cc <- substr(w, 2, 3)
    if (r %in% PLATE_ROWS && cc %in% PLATE_COLUMNS) {
      v <- long$SampleID[i]
      plate[plate$Row == r, cc] <- if (is.na(v)) "" else as.character(v)
    }
  }
  plate
}

# First 96-well plate of names found in a raw sheet (read_raw_sheet):
# a header row 1-12 (or 01-12), with the row letters A-H below it in the
# column on its left. The letters may be on consecutive rows (BEATOX
# layouts) or separated by other rows (sheet "Layout definitions" of the
# Varioskan exports: a row of names, then rows of groups and dilutions,
# for each plate row); the names are read on the rows of the letters.
# NULL when no plate is found, or when the plate only contains numbers
# (a plate of absorbance values, not of names).
read_layout_matrix <- function(raw) {
  m <- as.matrix(raw)
  nr <- nrow(m)
  nc <- ncol(m)
  if (nr < 9 || nc < 13) return(NULL)
  for (rr in 1:(nr - 8)) {
    for (cc in 2:(nc - 11)) {
      header <- to_numeric(m[rr, cc:(cc + 11)])
      if (anyNA(header) || !all(header == 1:12)) next
      letters_col <- toupper(trimws(m[(rr + 1):nr, cc - 1]))
      pos <- integer(0)
      start <- 1L
      for (L in PLATE_ROWS) {
        k <- which(letters_col == L)
        k <- k[k >= start]
        if (length(k) == 0) break
        pos <- c(pos, k[1])
        start <- k[1] + 1L
      }
      if (length(pos) != 8 || pos[1] != 1 || any(diff(pos) > 4)) next
      block <- m[rr + pos, cc:(cc + 11), drop = FALSE]
      values <- clean_text(as.vector(block))
      filled <- values[!is.na(values)]
      if (length(filled) > 0 && all(!is.na(to_numeric(filled)))) next
      values[is.na(values)] <- ""
      plate <- create_plate()
      for (j in seq_along(PLATE_COLUMNS)) {
        plate[[PLATE_COLUMNS[j]]] <- values[(j - 1) * 8 + seq_len(8)]
      }
      return(plate)
    }
  }
  NULL
}

# Blank wells named "Blank1", "Blank2"... (default names of the
# Varioskan software) are renamed "Blank" (modules other than SOD, where
# Blank1 and Blank2 are two different blanks).
normalize_blank_names <- function(plate) {
  for (cc in PLATE_COLUMNS) {
    plate[[cc]] <- sub("^[Bb][Ll][Aa][Nn][Kk][ _-]?[0-9]+$", "Blank", plate[[cc]])
  }
  plate
}

## Data files with the plate layout -------------------------------------

# Plate layout written in a data file: first sheet whose name contains
# "layout" (e.g., "Layout definitions" of the Varioskan
# exports) holding a 96-well plate of names. Returns list(plate, where)
# or NULL when the file does not contain a plate layout.
annotated_layout <- function(path) {
  sheets <- data_file_sheets(path)
  is_layout <- grepl(LAYOUT_SHEET_PATTERN, sheets, ignore.case = TRUE)
  for (s in sheets[is_layout]) {
    raw <- read_raw_sheet(path, s)
    plate <- if (nrow(raw) > 0) read_layout_matrix(raw) else NULL
    if (!is.null(plate)) return(list(plate = plate, where = paste0("sheet '", s, "'")))
  }
  NULL
}

# Same, with an error message when no plate layout is found.
annotated_layout_or_stop <- function(path, label = "Data file") {
  res <- annotated_layout(path)
  if (is.null(res)) {
    stop(
      label, ": no plate layout was found in the file. The file must contain a ",
      "sheet whose name contains 'Layout' (e.g., the sheet 'Layout definitions' ",
      "of the Varioskan exports) containing the well names laid out as a 96-well plate (Blank, standards, ",
      "SampleIDs); otherwise, enter the plate layout in tab 01. Plate Layout.",
      call. = FALSE
    )
  }
  res
}

# Order in which the end-point import functions read the sheets: sheets
# whose name contains "absorbance" or "abs" first, layout sheets last
# (a plate of names must never be read as absorbance values).
endpoint_sheet_order <- function(sheets) {
  prefer <- grepl("absorbance|abs", sheets, ignore.case = TRUE)
  lay <- grepl(LAYOUT_SHEET_PATTERN, sheets, ignore.case = TRUE)
  c(sheets[prefer & !lay], sheets[!prefer & !lay], sheets[lay])
}


## UI: source of the plate layout and Excel import -------------------------

# Choice of the source of the plate layout (top of tab 01).
#   prefix: id prefix of the module ("prot_", or ns("") in a Shiny module)
layout_source_ui <- function(prefix) {
  id <- paste0(prefix, "layout_source")
  tagList(
    radioButtons(
      id,
      "Plate layout",
      choices = c(
        "Enter the plate layout(s) in this tab" = "table",
        "The plate layout is already in the data file(s): skip this step" = "files"
      ),
      selected = "table",
      width = "100%"
    )
  )
}

# TRUE when the plate layouts must be read in the data files.
layout_from_files <- function(input, prefix = "") {
  identical(input[[paste0(prefix, "layout_source")]], "files")
}

## Brush of the plate tables -----------------------------------------------
# The brush box is linked to one or several plate tables (output ids).
# The choice of the name is kept in the page (JavaScript): painting does
# not need the server, and the plate table sends its new content to the
# server as after a manual edit.

plate_brush_ui <- function(table_ids, labels = character(0)) {
  btn <- function(value, text, cls = "") {
    tags$button(type = "button", class = paste("brush-btn", cls), `data-value` = value, text)
  }
  div(
    class = "plate-brush",
    `data-tables` = paste(table_ids, collapse = " "),
    span(class = "plate-brush-title", "Brush:"),
    btn("", "Off", "active brush-off"),
    lapply(labels, function(l) btn(l, l)),
    btn("__custom__", "Type a name:", "brush-custom-btn"),
    tags$input(type = "text", class = "brush-custom", placeholder = "e.g., T1-I1"),
    btn("__erase__", "Eraser", "brush-erase"),
    div(class = "plate-brush-help", em(
      "Choose a name (or type any other name in the text box), then click on ",
      "a well or drag over several wells to fill them. Choose 'Off' to type ",
      "the names directly in the cells."
    ))
  )
}

# JavaScript added to every plate table: fills the selected wells with
# the name of the brush when the selection is made with the mouse.
PLATE_BRUSH_JS <- "
function(el, x) {
  var hot = this.hot || el.hot;
  if (!hot && window.HTMLWidgets && HTMLWidgets.getInstance) {
    var inst = HTMLWidgets.getInstance(el);
    hot = inst && inst.hot;
  }
  if (!hot || el.dataset.brushReady === hot.guid) return;
  el.dataset.brushReady = hot.guid;
  var byMouse = false;
  el.addEventListener('mousedown', function() { byMouse = true; }, true);
  hot.addHook('afterSelectionEnd', function(r1, c1, r2, c2) {
    if (!byMouse) return;
    byMouse = false;
    var box = document.querySelector('.plate-brush[data-tables~=\"' + el.id + '\"]');
    if (!box) return;
    var active = box.querySelector('.brush-btn.active');
    if (!active) return;
    var v = active.getAttribute('data-value');
    if (v === null || v === '') return;
    if (v === '__custom__') {
      v = (box.querySelector('.brush-custom').value || '').trim();
      if (!v) return;
    }
    if (v === '__erase__') v = '';
    var changes = [];
    for (var r = Math.min(r1, r2); r <= Math.max(r1, r2); r++) {
      for (var c = Math.max(1, Math.min(c1, c2)); c <= Math.max(c1, c2); c++) {
        if (r >= 0) changes.push([r, c, v]);
      }
    }
    if (changes.length) hot.setDataAtCell(changes, 'beatox-brush');
  });
}
"

# Editable plate table (tab 01), with the brush.
plate_hot_table <- function(data) {
  rhandsontable(
    data,
    rowHeaders = NULL,
    stretchH = "all",
    height = PLATE_TABLE_HEIGHT
  ) |>
    hot_col("Row", readOnly = TRUE) |>
    htmlwidgets::onRender(PLATE_BRUSH_JS)
}

# Buttons of the brush box (active name) and of the context menu of the
# calibration plots.
plate_tools_js <- "
(function() {
  document.addEventListener('click', function(e) {
    var t = e.target;
    var btn = t && t.closest ? t.closest('.plate-brush .brush-btn') : null;
    if (btn) {
      var box = btn.closest('.plate-brush');
      box.querySelectorAll('.brush-btn').forEach(function(b) { b.classList.remove('active'); });
      btn.classList.add('active');
      if (btn.classList.contains('brush-custom-btn')) {
        var inp = box.querySelector('.brush-custom');
        if (inp) inp.focus();
      }
      return;
    }
    if (t && t.classList && t.classList.contains('brush-custom')) {
      var box2 = t.closest('.plate-brush');
      box2.querySelectorAll('.brush-btn').forEach(function(b) { b.classList.remove('active'); });
      var cb = box2.querySelector('.brush-custom-btn');
      if (cb) cb.classList.add('active');
      return;
    }
    // Context menu of the calibration plots
    var item = t && t.closest ? t.closest('.plot-menu-item') : null;
    if (item && window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(item.getAttribute('data-input'), {
        action: item.getAttribute('data-action'),
        well: item.getAttribute('data-well'),
        nonce: Math.random()
      }, { priority: 'event' });
    }
    document.querySelectorAll('.plot-menu').forEach(function(m) { m.style.display = 'none'; });
  });
  document.addEventListener('contextmenu', function(e) {
    var box = e.target && e.target.closest ? e.target.closest('.hover-plot[data-menu-id]') : null;
    if (!box || !window.Shiny || !Shiny.setInputValue) return;
    var img = box.querySelector('img');
    if (!img) return;
    e.preventDefault();
    var r = img.getBoundingClientRect();
    Shiny.setInputValue(box.getAttribute('data-menu-id'), {
      x: e.clientX - r.left,
      y: e.clientY - r.top,
      nonce: Math.random()
    }, { priority: 'event' });
  });
  document.addEventListener('keydown', function(e) {
    if (e.key === 'Escape') {
      document.querySelectorAll('.plot-menu').forEach(function(m) { m.style.display = 'none'; });
    }
  });
  // Frozen tab bar: the first bar of tabs of each page (tabs 01, 02...
  // of a module) stays at the top of the window when the page scrolls.
  function stickTabs() {
    document.querySelectorAll('.tab-pane[id^=shiny-tab-]').forEach(function(pane) {
      var bar = pane.querySelector('ul.nav');
      if (bar) bar.classList.add('beatox-sticky-tabs');
    });
  }
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', stickTabs);
  } else {
    stickTabs();
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', stickTabs);
})();
"

plate_tools_css <- "
  .plate-brush {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px;
    margin: 6px 0 10px 0;
    padding: 8px 10px;
    background-color: #f4f6f9;
    border: 1px solid #d6dde6;
    border-radius: 6px;
  }

  .plate-brush-title {
    font-weight: 700;
    margin-right: 4px;
  }

  .plate-brush .brush-btn {
    border: 1px solid #9aa9b8;
    background-color: #ffffff;
    border-radius: 4px;
    padding: 2px 9px;
    font-size: 14px;
    cursor: pointer;
  }

  .plate-brush .brush-btn.active {
    background-color: #2e7d9a;
    border-color: #2e7d9a;
    color: #ffffff;
  }

  .plate-brush .brush-custom {
    width: 120px;
    padding: 2px 6px;
    border: 1px solid #9aa9b8;
    border-radius: 4px;
    font-size: 14px;
  }

  .plate-brush-help {
    flex-basis: 100%;
    font-size: 13px;
    color: #555555;
  }

  .plot-menu {
    position: absolute;
    z-index: 200;
    background-color: #ffffff;
    border: 1px solid #555555;
    border-radius: 5px;
    box-shadow: 0 2px 8px rgba(0, 0, 0, 0.25);
    padding: 4px 0;
    min-width: 200px;
  }

  .plot-menu-item {
    display: block;
    width: 100%;
    text-align: left;
    border: none;
    background: none;
    padding: 5px 14px;
    font-size: 15px;
    cursor: pointer;
  }

  .plot-menu-item:hover {
    background-color: #e8f1f5;
  }

  .plot-menu-note {
    padding: 5px 14px;
    font-size: 14px;
    color: #666666;
  }

  .beatox-sticky-tabs {
    position: sticky;
    top: 0;
    z-index: 1030;
    background-color: #f4f6f9;
    padding-top: 6px;
    box-shadow: 0 3px 4px -3px rgba(0, 0, 0, 0.25);
  }

  .plot-menu-hint {
    font-size: 13px;
    color: #555555;
  }
"


## Context menu of the calibration plots -----------------------------------

# Position (CSS pixels of the image) of the points recorded for the plot
# output 'id' (hover_capture). NULL when there is no point.
hover_pixels <- function(session, id) {
  pts <- session$userData$hover_points[[id]]
  if (is.null(pts) || nrow(pts) == 0) return(NULL)

  # ggplot graph: positions from the mapping of the last hover event
  # (data domain and pixel range of the panel)
  if (isTRUE(attr(pts, "gg"))) {
    h <- session$input[[paste0(id, "_hover")]]
    if (is.null(h) || is.null(h$domain) || is.null(h$range)) return(NULL)
    rx <- if (!is.null(h$img_css_ratio$x)) h$img_css_ratio$x else 1
    ry <- if (!is.null(h$img_css_ratio$y)) h$img_css_ratio$y else 1
    tx <- function(v, lg) if (!is.null(lg) && !is.na(lg)) log(v, lg) else v
    xs <- tx(pts$x, h$log$x)
    ys <- tx(pts$y, h$log$y)
    pts$px <- (h$range$left + (xs - h$domain$left) / (h$domain$right - h$domain$left) *
                 (h$range$right - h$range$left)) / rx
    pts$py <- (h$range$bottom - (ys - h$domain$bottom) / (h$domain$top - h$domain$bottom) *
                 (h$range$bottom - h$range$top)) / ry
    return(pts)
  }

  # (inside a Shiny module, clientData uses the namespaced id)
  W <- session$clientData[[paste0("output_", session$ns(id), "_width")]]
  H <- session$clientData[[paste0("output_", session$ns(id), "_height")]]
  if (is.null(W) || is.null(H)) return(NULL)

  # renderPlot uses 72 pixels per inch (CSS pixels)
  ppi <- 72
  inner_l <- pts$omi_l * ppi
  inner_t <- pts$omi_t * ppi
  inner_w <- W - (pts$omi_l + pts$omi_r) * ppi
  inner_h <- H - (pts$omi_t + pts$omi_b) * ppi

  fig_l <- inner_l + (pts$col - 1) * inner_w / pts$ncol
  fig_r <- inner_l + pts$col * inner_w / pts$ncol
  fig_t <- inner_t + (pts$row - 1) * inner_h / pts$nrow
  fig_b <- inner_t + pts$row * inner_h / pts$nrow

  plot_l <- fig_l + pts$mai_l * ppi
  plot_r <- fig_r - pts$mai_r * ppi
  plot_t <- fig_t + pts$mai_t * ppi
  plot_b <- fig_b - pts$mai_b * ppi

  pts$px <- plot_l + (pts$x - pts$usr_x1) / (pts$usr_x2 - pts$usr_x1) * (plot_r - plot_l)
  pts$py <- plot_b - (pts$y - pts$usr_y1) / (pts$usr_y2 - pts$usr_y1) * (plot_b - plot_t)
  pts
}

# Server of the context menu (right click) of a calibration plot: the
# menu proposes to remove the well(s) under the mouse. 'on_remove' is
# called with the wells to remove (the same function as the button
# "Remove selected wells" of the table of the calibration wells).
plot_well_menu_server <- function(input, output, session, id, on_remove) {
  output[[paste0(id, "_menu")]] <- renderUI({
    click <- input[[paste0(id, "_rclick")]]
    req(click, click$x, click$y)
    pts <- hover_pixels(session, id)
    box_style <- sprintf("left: %.0fpx; top: %.0fpx;", click$x + 4, click$y + 4)

    hit <- NULL
    if (!is.null(pts) && "key" %in% names(pts)) {
      pts <- pts[!is.na(pts$key) & is.finite(pts$px) & is.finite(pts$py), , drop = FALSE]
      if (nrow(pts) > 0) {
        d <- sqrt((pts$px - click$x)^2 + (pts$py - click$y)^2)
        best <- which.min(d)
        if (d[best] <= HOVER_PIXELS) hit <- pts[d <= d[best] + 2, , drop = FALSE]
      }
    }

    if (is.null(hit)) {
      return(div(
        class = "plot-menu", style = box_style, `data-nonce` = click$nonce,
        div(class = "plot-menu-note", "Right-click on a point to remove its well.")
      ))
    }

    hit <- hit[!duplicated(hit$key), , drop = FALSE]
    div(
      class = "plot-menu", style = box_style, `data-nonce` = click$nonce,
      lapply(seq_len(nrow(hit)), function(i) {
        title <- sub("^Well ", "", sub("(?s)\n.*$", "", hit$label[i], perl = TRUE))
        tags$button(
          type = "button",
          class = "plot-menu-item",
          `data-input` = session$ns(paste0(id, "_menu_action")),
          `data-action` = "remove",
          `data-well` = hit$key[i],
          paste0("Remove the well ", title)
        )
      })
    )
  })

  observeEvent(input[[paste0(id, "_menu_action")]], {
    a <- input[[paste0(id, "_menu_action")]]
    if (identical(a$action, "remove") && !is.null(a$well) && nzchar(a$well)) {
      on_remove(a$well)
    }
  })
}


## Figure of the calibration curve in the Excel exports --------------------

# Figure(s) of the calibration curve(s) in the exports. They are placed
# on the first exported sheet of 'placements' (named list: sheet ->
# number of columns of its table), to the right of the table, one below
# the other; when none of these sheets is exported, on their own sheet
# "Calibration Curve - Figure". 'draw' is a function drawing one figure,
# or a list of such functions (one per calibration curve). The figures
# are drawn at the size of the PNG downloads (9 x 6.75 in) and shown
# smaller in the workbook (display_scale), so that their text keeps the
# same proportions. Returns the name of the sheet (NULL on failure).
add_calibration_figure <- function(wb, draw,
                                   placements = list("Calibration Wells" = 6, "Calibration Curve" = 3),
                                   width = 9, height = 6.75, res = 200, display_scale = 0.4) {
  draws <- if (is.function(draw)) list(draw) else draw
  target <- intersect(names(placements), names(wb))
  if (length(target) == 0) {
    sheet <- "Calibration Curve - Figure"
    openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)
    start_col <- 2
  } else {
    sheet <- target[1]
    start_col <- placements[[sheet]] + 2
  }
  # rows of 15 points (default height) taken by one figure, plus a gap
  rows_per_figure <- ceiling(height * display_scale * 72 / 15) + 2
  ok <- FALSE
  for (i in seq_along(draws)) {
    img <- tempfile(fileext = ".png")
    grDevices::png(img, width = width, height = height, units = "in", res = res)
    drawn <- tryCatch({
      draws[[i]]()
      TRUE
    }, error = function(e) FALSE, finally = grDevices::dev.off())
    if (!drawn) next
    openxlsx::insertImage(
      wb, sheet, img, width = width * display_scale, height = height * display_scale,
      units = "in", startRow = 1 + (i - 1) * rows_per_figure, startCol = start_col
    )
    ok <- TRUE
  }
  if (ok) sheet else NULL
}

# Added to the import message when the layouts were read in the files.
LAYOUT_FROM_FILES_NOTE <- paste0(
  " The plate layouts were read from the data files and copied to tab 01. ",
  "Plate Layout. Check them, and enter the dilution factors (and volumes) ",
  "in the table of tab 01."
)


## Standards -------------------------------------------------------------

# Wells of the standards ("Std<concentration>", e.g., Std0.2).
is_standard_name <- function(x) {
  !is.na(x) & grepl(PROT_STD_PATTERN, trimws(x))
}


## Calibration curve used by each plate ------------------------------------
# Modules with a calibration curve: every plate may hold blanks,
# standards and samples. A plate with standards uses its own curve; a
# plate without standards uses the only curve, or the curve chosen by the
# operator when several plates have standards (analyses on several days).
#   n_plates   : number of plates
#   std_plates : numbers of the plates that contain standards
#   chosen     : plate of the curve chosen for each plate (vector of
#                length n_plates; ignored for the plates with standards)
# Returns the number of the plate of the curve used by each plate.
curve_assignment <- function(n_plates, std_plates, chosen = NULL) {
  if (length(std_plates) == 0) {
    stop(
      "No plate contains standards (Std...): at least one plate must hold the ",
      "standards and blanks of the calibration curve.",
      call. = FALSE
    )
  }
  vapply(seq_len(n_plates), function(k) {
    if (k %in% std_plates) return(as.integer(k))
    if (length(std_plates) == 1) return(as.integer(std_plates))
    ch <- if (!is.null(chosen) && length(chosen) >= k) suppressWarnings(as.integer(chosen[[k]])) else NA_integer_
    if (is.na(ch) || !ch %in% std_plates) {
      stop(
        "Plate ", k, " has no standards: choose the calibration curve (plate with ",
        "standards) to use for it.",
        call. = FALSE
      )
    }
    ch
  }, integer(1))
}

# Choice of the curve of the plates without standards (tab 03), shown
# when several plates have standards.
#   prefix : id prefix of the module; inputs <prefix>curve_for_<k>
curve_assignment_ui <- function(prefix, n_plates, std_plates) {
  no_std <- setdiff(seq_len(n_plates), std_plates)
  if (length(std_plates) <= 1 || length(no_std) == 0) return(NULL)
  choices <- setNames(as.character(std_plates), paste("Curve of plate", std_plates))
  div(
    class = "example-note",
    strong("Several calibration curves: "),
    "choose the curve used for each plate without standards.",
    fluidRow(lapply(no_std, function(k) {
      column(
        3,
        selectInput(paste0(prefix, "curve_for_", k), paste("Plate", k), choices = choices)
      )
    }))
  )
}

# Curves chosen in the interface (vector of length n_plates).
curve_choices <- function(input, prefix, n_plates) {
  vapply(seq_len(n_plates), function(k) {
    v <- input[[paste0(prefix, "curve_for_", k)]]
    if (is.null(v)) NA_character_ else as.character(v)
  }, character(1))
}

# Part of an import (combine_plate_imports()) restricted to some wells:
# data_long given, data_wide reduced to the same wells (and plates).
subset_import <- function(imp, data_long) {
  out <- imp
  out$data_long <- data_long
  if (!is.null(imp$data_wide)) {
    keep <- intersect(names(imp$data_wide), c("Plate", "Time_min", unique(data_long$Well)))
    w <- imp$data_wide[, keep, drop = FALSE]
    if ("Plate" %in% names(w)) w <- w[w$Plate %in% unique(plate_of(data_long$Well)), , drop = FALSE]
    out$data_wide <- w
  }
  out
}
