# Shared constants and utility functions (all modules) =====================

# DT tables keep the presentation of the DataTables library, whatever
# the Bootstrap theme of the application.
datatable <- function(..., style = "default") {
  DT::datatable(..., style = style)
}


## Global constants (shared by all modules) --------------------------------

PLATE_ROWS <- LETTERS[1:8]
PLATE_COLUMNS <- sprintf("%02d", 1:12)
ALL_WELLS <- paste0(
  rep(PLATE_ROWS, each = length(PLATE_COLUMNS)),
  rep(PLATE_COLUMNS, times = length(PLATE_ROWS))
)

# Version of the application: the ONLY place where it is written.
# It is reused by the title of the app and by every export.
BEATOX_VERSION <- "1.0.0"
BEATOX_YEAR <- "2026"
APP_VERSION <- paste("BEATOX", BEATOX_VERSION)

# Developer of the application (sidebar, Home page, exports).
BEATOX_AUTHOR <- "Colleen Guinle"
BEATOX_ORCID <- "https://orcid.org/0009-0004-5287-6087"
BEATOX_AFFILIATION <- "ISOMer laboratory, Nantes Universit\u00e9, France"
BEATOX_GITHUB <- "https://github.com/colleenguinle/BEATOX"

# Height (px) of the plate layout tables: the 8 rows of the plate and
# the header, without empty space below the table.
PLATE_TABLE_HEIGHT <- 235

# Colors of the interface (theme inspired by the 'Deep Navy Academic'
# palette of the shinyssdtools application)
THEME_PRIMARY <- "#2e7d9a"   # buttons, links, active tabs
THEME_NAVBAR <- "#1e3a5f"    # navigation bar, headings
THEME_LIGHT <- "#f4f6f9"     # light background of the boxes


# Text sizes of every plot of the application (character expansion,
# 'cex'): the same values are used in all the plots so that titles, axis
# titles, names of the conditions and variables, graduations and legends
# have the same size everywhere.
PLOT_TEXT <- c(
  main = 2.0,    # plot titles
  lab = 1.8,     # axis titles
  names = 1.55,  # names of the conditions and of the variables
  axis = 1.55,   # graduations
  legend = 1.55, # legends (text and titles)
  note = 1.15    # small annotations (statistical results, labels of points)
)

# par() settings of the text sizes.
plot_text_par <- function() {
  list(cex = 1, cex.main = PLOT_TEXT[["main"]], cex.lab = PLOT_TEXT[["lab"]],
       cex.axis = PLOT_TEXT[["axis"]])
}

DEFAULT_R2_THRESHOLD <- 0.975
MIN_REGRESSION_POINTS <- 5

# Bradford standards are named Std<concentration in mg/mL>: Std0.2, Std1.0 ...
PROT_STD_PATTERN <- "^Std[0-9]+([.,][0-9]+)?$"


## Shared utility functions ------------------------------------------------

clean_text <- function(x) {
  x <- as.character(x)
  # Invisible characters often pasted from Excel or Word (non-breaking
  # space, zero-width spaces, byte order mark) are treated as spaces.
  x <- gsub("[\u00a0\u2007\u202f]", " ", x, perl = TRUE)
  x <- gsub("[\u200b\u200c\u200d\u2060\ufeff]", "", x, perl = TRUE)
  x <- trimws(x)
  x[x == ""] <- NA_character_
  x
}


to_numeric <- function(x) {
  if (is.numeric(x)) {
    return(x)
  }
  x <- as.character(x)
  x <- gsub(",", ".", x)
  suppressWarnings(as.numeric(x))
}


# Format numeric values with 4 decimals. Display/export only -
# internal calculations always keep their full numerical precision.

format_sig4 <- function(x) {
  if (length(x) == 0) return(x)
  if (is.numeric(x)) {
    return(ifelse(is.na(x), NA_character_, sprintf("%.4f", x)))
  }
  x
}

# TRUE for a numeric column whose non-missing values are all whole
# numbers (time in minutes, volumes, dilution factors, counts...):
# such columns are displayed without decimals.
is_whole_column <- function(x) {
  if (!is.numeric(x)) return(FALSE)
  v <- x[!is.na(x)]
  length(v) > 0 && all(is.finite(v)) && all(abs(v - round(v)) < 1e-9)
}

# Display helper: converts the whole-number numeric columns to
# integers (renderTable then prints them without decimals).
integerize_whole <- function(df) {
  if (!is.data.frame(df)) return(df)
  for (col in names(df)) {
    if (is_whole_column(df[[col]]) && all(abs(df[[col]][!is.na(df[[col]])]) < .Machine$integer.max)) {
      df[[col]] <- as.integer(round(df[[col]]))
    }
  }
  df
}

format_table_sig4 <- function(df, integer_columns = character(0)) {
  if (!is.data.frame(df)) return(df)
  numeric_columns <- names(df)[vapply(df, is.numeric, logical(1))]
  integer_columns <- union(
    integer_columns,
    numeric_columns[vapply(df[numeric_columns], is_whole_column, logical(1))]
  )
  numeric_columns <- setdiff(numeric_columns, integer_columns)
  if (length(numeric_columns) > 0) {
    df[numeric_columns] <- lapply(df[numeric_columns], format_sig4)
  }
  if (length(integer_columns) > 0) {
    integer_columns <- intersect(integer_columns, names(df))
    df[integer_columns] <- lapply(df[integer_columns], function(x) {
      ifelse(is.na(x), NA_character_, formatC(x, format = "f", digits = 0))
    })
  }
  df
}

# Export helper: keeps numeric cells numeric, rounded to 4 decimals.
round_numeric <- function(df, digits = 4) {
  if (!is.data.frame(df)) return(df)
  is_num <- vapply(df, is.numeric, logical(1))
  df[is_num] <- lapply(df[is_num], round, digits = digits)
  df
}


# "a.u." (arbitrary units) is used as the conventional unit label of
# absorbance, which is a dimensionless quantity.
AU_NOTE <- paste0(
  "Absorbance is dimensionless: a.u. (absorbance units) ",
  "is the conventional label used for absorbance values, not an SI unit."
)

## R² acceptance rule (shared by every R² threshold of the app) ------------
# an R² is accepted when it is greater than or equal to the threshold
# (no rounding).

R2_RULE_TEXT <- paste0(
  "An R\u00b2 is accepted when it is greater than or equal to the threshold ",
  "(the R\u00b2 is not rounded)."
)

r2_ok <- function(r2, threshold) {
  if (is.null(threshold) || length(threshold) == 0 || is.na(threshold)) {
    threshold <- DEFAULT_R2_THRESHOLD
  }
  !is.na(r2) & r2 >= threshold - 1e-12
}

# Text listing the wells whose regression does not meet the R²
# threshold, e.g., "A01 (T1I1, R² = 0.9512)".
r2_flagged_text <- function(df) {
  bad <- df[!df$R2_OK, , drop = FALSE]
  if (nrow(bad) == 0) return("")
  paste0(
    bad$Well, " (", bad$SampleID, ", R\u00b2 = ",
    ifelse(is.na(bad$R2), "NA", sprintf("%.4f", bad$R2)), ")",
    collapse = ", "
  )
}

# DT table in which the rows that do not meet the R² threshold
# (R2_OK = No) are highlighted in red.
r2_datatable <- function(df, selection = "multiple", page_length = 15) {
  disp <- format_table_sig4(df)
  has_flag <- "R2_OK" %in% names(df)
  if (has_flag) {
    disp$R2_OK <- ifelse(df$R2_OK %in% TRUE, "Yes", "No")
  }
  dt <- datatable(
    disp,
    selection = list(mode = selection),
    options = list(pageLength = page_length, scrollX = TRUE),
    rownames = FALSE
  )
  if (has_flag) {
    dt <- dt |>
      formatStyle(
        "R2_OK",
        target = "row",
        backgroundColor = styleEqual("No", "#f8d7da"),
        color = styleEqual("No", "#7a0010")
      )
  }
  dt
}


## Clickable bibliographic references (DOI links) --------------------------

# One step of a calculation: number, title, formula and explanation.
# 'extra' (optional) is displayed below the explanation, e.g., a small
# table of the parameters used in the step.
# Order: formula, table of the parameters ('extra', see param_table()),
# then the explanation given in '...' (optional, only when the table does
# not say it all).
calc_step <- function(number, title, formula, ..., extra = NULL) {
  div(
    class = "calc-step",
    div(class = "calc-step-title", span(class = "calc-step-number", number), title),
    div(class = "formula", HTML(formula)),
    if (!is.null(extra)) div(class = "calc-step-extra", extra),
    if (length(list(...)) > 0) p(...)
  )
}

# Small table of parameters (name, unit, description) used inside a
# calculation step. 'rows' is a list of character vectors of length 3.
param_table <- function(rows) {
  tags$table(
    class = "table table-bordered parameter-table",
    tags$thead(tags$tr(tags$th("Parameter"), tags$th("Unit"), tags$th("Description"))),
    tags$tbody(lapply(rows, function(r) {
      tags$tr(tags$td(HTML(r[1])), tags$td(HTML(r[2])), tags$td(HTML(r[3])))
    }))
  )
}


## Calibration range of the samples (Proteins, LOOH) -----------------------
# Status of a value read on a calibration curve, compared with the
# range of the standards used in the regression.

range_status <- function(value, min_value, max_value) {
  case_when(
    is.na(value) ~ "Invalid: no value",
    value < min_value ~ "Below calibration range",
    value > max_value ~ "Above calibration range",
    TRUE ~ "OK"
  )
}

is_outside_range <- function(status) {
  status %in% c("Below calibration range", "Above calibration range")
}

# Mean and SD of the technical replicates of each sample. Wells with
# an "Invalid" status are never used; wells outside the calibration
# range are used only when include_outside = TRUE. 'Wells not used'
# lists the wells left out of the mean and why.
mean_by_sample <- function(replicates, value_col, mean_name, sd_name,
                           include_outside = FALSE, keep_first = character(0)) {
  replicates |>
    mutate(
      .value = .data[[value_col]],
      .use = (Status == "OK" | (isTRUE(include_outside) & is_outside_range(Status))) &
        !is.na(.value),
      .why = ifelse(.use, NA_character_, tolower(sub("^Invalid: ", "invalid, ", Status)))
    ) |>
    group_by(SampleID) |>
    summarise(
      across(all_of(keep_first), first),
      N_wells = n(),
      N_used = sum(.use),
      `Wells not used` = if (all(.use)) "" else paste0(Well[!.use], " (", .why[!.use], ")", collapse = ", "),
      !!mean_name := ifelse(N_used > 0, mean(.value[.use]), NA_real_),
      !!sd_name := ifelse(N_used > 1, sd(.value[.use]), NA_real_),
      .groups = "drop"
    )
}

# Message listing the wells outside the calibration range, with the
# recommended handling. 'what' names the quantity (e.g., "protein
# concentration"), 'below_tip' / 'above_tip' give the advice.
range_warning_ui <- function(replicates) {
  outside <- replicates |> filter(Status %in% c("Below calibration range", "Above calibration range"))
  invalid <- replicates |> filter(str_detect(Status, "^Invalid"))

  if (nrow(outside) == 0 && nrow(invalid) == 0) {
    return(div(class = "success-text", "All technical replicates fall within the calibration range."))
  }

  tagList(
    if (nrow(outside) > 0) {
      div(
        class = "warning-text",
        paste0(
          nrow(outside), " well(s) outside the calibration range: ",
          paste(outside$Well, collapse = ", "),
          ". These values are extrapolated: adjust the dilution of these samples if possible."
        )
      )
    },
    if (nrow(invalid) > 0) {
      div(
        class = "warning-text",
        p(paste0(nrow(invalid), " invalid well(s) (no value): ", paste(invalid$Well, collapse = ", "), "."))
      )
    },
    p(em(
      "By default, the wells outside the calibration range are not used in ",
      "the means (see 'Wells not used'). Check the box above the mean results ",
      "to include them (extrapolated values, to be reported as such)."
    ))
  )
}

# Explanation box of the Status column (Proteins, LOOH).
range_status_box_ui <- function(quantity) {
  div(
    class = "formula-box",
    h3("Status of each well"),
    tags$ul(
      tags$li(strong("OK: "), quantity, " within the range of the standards used in the curve."),
      tags$li(
        strong("Below / Above calibration range: "),
        quantity, " outside the range of the standards used (extrapolation). ",
        "Not used in the means unless the box above the mean results is checked."
      ),
      tags$li(strong("Invalid: "), "no value could be calculated.")
    )
  )
}

MEAN_COLUMNS_TEXT <- paste0(
  "N_wells: number of wells of the sample; N_used: number of wells used ",
  "in the mean; Wells not used: wells left out of the mean, and why."
)

# Colors of the Status column in the technical replicate tables.
style_status <- function(dt) {
  levels_bad <- c(
    "Below calibration range", "Above calibration range", "Outside calibration range",
    "Invalid: no value", "Invalid: no slope",
    "Invalid: % inhibition <= 0%", "Invalid: % inhibition >= 100%"
  )
  dt |>
    formatStyle(
      "Status",
      color = styleEqual(levels_bad, c("#b35c00", "#b35c00", "#b35c00", rep("#b00020", 4))),
      fontWeight = styleEqual(levels_bad, rep("600", length(levels_bad)))
    )
}



## Collapsible check tables (closed by default) ----------------------------
# dilution factors displayed just before a "Calculate" button.

check_details <- function(title, ...) {
  tags$details(
    class = "check-details",
    tags$summary(title),
    div(class = "check-details-body", ...)
  )
}


## Graph options (statistical results, graph title, axis titles) -----------
# results shown or not, graph title and axis titles chosen by the
# user (an empty field keeps the default text).

# Text of a graph: the text typed by the user, or the default text.
graph_text <- function(custom, default) {
  if (is.null(custom) || length(custom) == 0 || is.na(custom[1]) ||
      !nzchar(trimws(custom[1]))) {
    return(default)
  }
  custom[1]
}

# Statistical results are shown unless the user unticks the box
# (also when the option has not been displayed yet).
graph_show_stats <- function(x) !identical(x, FALSE)


## Plot hover: name of the well (or sample) under the mouse ----------------
# The plotting functions call hover_record(x, y, label) for every
# set of points they draw. While a plot is rendered on screen
# (hover_capture), these points are stored with the geometry of
# their panel (layout position, margins in inches, axis limits),
# which does not depend on the size of the image. When the mouse
# moves over the plot, the nearest point (within a few pixels) is
# shown in a tooltip. Outside hover_capture (PNG downloads),
# hover_record does nothing.

HOVER_ENV <- new.env()
HOVER_ENV$active <- FALSE
HOVER_ENV$points <- NULL
HOVER_ENV$build_only <- FALSE
HOVER_PIXELS <- 14

# key (optional): identifier of each point (e.g., the well), used by the
# context menu of the calibration plots (plot_well_menu_server).
hover_record <- function(x, y, label, key = NA_character_) {
  if (!isTRUE(HOVER_ENV$active)) return(invisible(NULL))
  n <- max(length(x), length(y))
  if (n == 0) return(invisible(NULL))
  x <- rep_len(as.numeric(x), n)
  y <- rep_len(as.numeric(y), n)
  label <- rep_len(as.character(label), n)
  key <- rep_len(as.character(key), n)
  ok <- is.finite(x) & is.finite(y)
  if (!any(ok)) return(invisible(NULL))
  pr <- par(c("mfg", "mai", "usr", "xlog", "ylog", "omi"))
  HOVER_ENV$points <- rbind(
    HOVER_ENV$points,
    data.frame(
      x = if (pr$xlog) log10(x[ok]) else x[ok],
      y = if (pr$ylog) log10(y[ok]) else y[ok],
      label = label[ok],
      key = key[ok],
      row = pr$mfg[1], col = pr$mfg[2], nrow = pr$mfg[3], ncol = pr$mfg[4],
      mai_b = pr$mai[1], mai_l = pr$mai[2], mai_t = pr$mai[3], mai_r = pr$mai[4],
      omi_b = pr$omi[1], omi_l = pr$omi[2], omi_t = pr$omi[3], omi_r = pr$omi[4],
      usr_x1 = pr$usr[1], usr_x2 = pr$usr[2], usr_y1 = pr$usr[3], usr_y2 = pr$usr[4],
      stringsAsFactors = FALSE
    )
  )
  invisible(NULL)
}

# Draws a plot (draw is evaluated lazily) and stores its hover points
# for the plot output 'id'.
# ggplot graphs (beatox_plot()): the graph is returned, so that
# renderPlot() prints it and maps the mouse positions to the data; its
# hover points are stored with the mark "gg" (positions computed from the
# hover events, see hover_pixels()).
hover_capture <- function(session, id, draw) {
  HOVER_ENV$active <- TRUE
  HOVER_ENV$points <- NULL
  gg <- NULL
  on.exit({
    ud <- session$userData
    if (!is.null(gg)) {
      pts <- gg$hover
      if (!is.null(pts)) attr(pts, "gg") <- TRUE
      ud$hover_points[[id]] <- pts
    } else {
      ud$hover_points[[id]] <- HOVER_ENV$points
    }
    HOVER_ENV$active <- FALSE
    HOVER_ENV$points <- NULL
  })
  res <- draw
  if (inherits(res, "beatox_plot")) {
    # single ggplot graph: returned (mapping of the mouse by Shiny);
    # patchwork figures, heatmaps...: printed here, without tooltip
    if (inherits(res$plot, "ggplot") && !inherits(res$plot, "patchwork")) {
      gg <- res
      return(res$plot)
    }
    print(res$plot)
  }
  invisible(NULL)
}

# plotOutput with hover events and a tooltip placeholder.
# menu = TRUE: right click on a point opens a context menu (removal of
# the well, see plot_well_menu_server).
hover_plot_output <- function(id, height = "450px", menu = FALSE) {
  div(
    class = "hover-plot",
    `data-hover-id` = paste0(id, "_hover"),
    `data-menu-id` = if (menu) paste0(id, "_rclick"),
    plotOutput(
      id,
      height = height,
      hover = hoverOpts(
        paste0(id, "_hover"),
        delay = 80,
        delayType = "throttle",
        clip = FALSE,
        nullOutside = FALSE
      )
    ),
    uiOutput(paste0(id, "_tooltip")),
    if (menu) uiOutput(paste0(id, "_menu")),
    if (menu) p(class = "plot-menu-hint", em(
      "Right-click on a point of the curve to remove its well (same as the ",
      "button 'Remove selected wells' below)."
    ))
  )
}

# Server side: tooltip of the plot output 'id'.
hover_tooltip_server <- function(input, output, session, id) {
  output[[paste0(id, "_tooltip")]] <- renderUI({
    h <- input[[paste0(id, "_hover")]]
    req(h, h$coords_css)
    pts <- hover_pixels(session, id)
    req(!is.null(pts), nrow(pts) > 0)
    px <- pts$px
    py <- pts$py

    d <- sqrt((px - h$coords_css$x)^2 + (py - h$coords_css$y)^2)
    req(any(is.finite(d)))
    best <- which.min(d)
    req(d[best] <= HOVER_PIXELS)

    # every point drawn at (almost) the same position is listed
    same <- which(d <= d[best] + 2)
    labels <- unique(pts$label[same])

    div(
      class = "plot-tooltip",
      style = sprintf(
        "left: %.0fpx; top: %.0fpx;",
        px[best] + 14,
        py[best] + 10
      ),
      HTML(paste(
        vapply(labels, function(l) gsub("\n", "<br>", htmltools::htmlEscape(l)), character(1)),
        collapse = "<hr style='margin:4px 0;'>"
      ))
    )
  })
}


extract_well <- function(x) {
  str_extract(
    x,
    "\\([A-H](0[1-9]|1[0-2])\\)"
  ) |>
    str_remove_all("[()]")
}


# Well of a column header: "Abs (A01)" (Varioskan) or a header that is
# only a well name ("A01", "A1", "a1"). NA for the other headers.
well_from_header <- function(x) {
  x <- trimws(as.character(x))
  out <- extract_well(x)
  m <- regmatches(x, regexec("^([A-Ha-h])0?([1-9]|1[0-2])$", x))
  plain <- vapply(m, function(v) if (length(v) == 3) sprintf("%s%02d", toupper(v[2]), as.integer(v[3])) else NA_character_, "")
  ifelse(is.na(out), plain, out)
}

# Time values in seconds: numbers, or "h:mm:ss" / "mm:ss" text.
parse_time_values <- function(x) {
  x <- trimws(as.character(x))
  out <- to_numeric(x)
  hms <- !is.na(x) & grepl("^[0-9]+(:[0-9]{1,2}){1,2}([.,][0-9]+)?$", x)
  if (any(hms)) {
    out[hms] <- vapply(strsplit(x[hms], ":", fixed = TRUE), function(p) {
      p <- to_numeric(p)
      sum(p * 60^(rev(seq_along(p)) - 1))
    }, numeric(1))
  }
  out
}


create_plate <- function() {

  plate <- matrix(
    "",
    nrow = length(PLATE_ROWS),
    ncol = length(PLATE_COLUMNS),
    dimnames = list(
      PLATE_ROWS,
      PLATE_COLUMNS
    )
  )

  plate <- as.data.frame(
    plate,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  plate <- cbind(
    Row = rownames(plate),
    plate,
    stringsAsFactors = FALSE
  )

  rownames(plate) <- NULL

  plate
}


plate_to_long <- function(plate) {

  plate |>
    pivot_longer(
      cols = -Row,
      names_to = "Column",
      values_to = "SampleID"
    ) |>
    mutate(
      Well = paste0(Row, Column),
      SampleID = clean_text(SampleID)
    ) |>
    select(
      Well,
      SampleID
    )
}

## Sample table: dilution factors and sample volumes -----------------------
# Shared by every module that quantifies samples. One row per
# SampleID of the sample plate, filled in tab 01. Plate Layout:
#   Dilution_factor  : dilution of the extract before the assay.
#                      "16", "1/16" and "0.0625" all mean a 16-fold
#                      dilution (the result is multiplied by 16);
#                      "1" = no dilution.
#   Sample_volume_uL : volume of (diluted) extract loaded in the
#                      well, in µL (modules that need it only).

parse_dilution <- function(x) {

  x <- clean_text(x)
  out <- rep(NA_real_, length(x))

  for (i in seq_along(x)) {

    xi <- x[i]

    if (is.na(xi)) {
      next
    }

    xi <- gsub("\\s", "", xi)
    # "x32", "×32", "32x" and "1:32" are accepted as well
    xi <- sub("^[xX\u00d7]", "", xi, perl = TRUE)
    xi <- sub("[xX\u00d7]$", "", xi, perl = TRUE)

    if (str_detect(xi, "^1[/:][0-9]+([.,][0-9]+)?$")) {
      out[i] <- to_numeric(str_remove(xi, "^1[/:]"))
    } else {
      value <- to_numeric(xi)
      if (!is.na(value) && value > 0 && value < 1) {
        value <- 1 / value
      }
      out[i] <- value
    }
  }

  out
}


empty_sample_table <- function(with_volume = TRUE) {
  df <- data.frame(
    SampleID = character(0),
    Dilution_factor = character(0),
    stringsAsFactors = FALSE
  )
  if (with_volume) {
    df$Sample_volume_uL <- numeric(0)
  }
  df
}


# Builds the table for the current SampleIDs, keeping the values
# already entered for SampleIDs that are still on the plate.
merge_sample_table <- function(
    current,
    ids,
    with_volume = TRUE,
    default_volume = NA_real_
) {

  if (is.null(default_volume) || length(default_volume) == 0 ||
      is.na(default_volume)) {
    default_volume <- NA_real_
  }

  new <- data.frame(
    SampleID = ids,
    Dilution_factor = rep("1", length(ids)),
    stringsAsFactors = FALSE
  )

  if (with_volume) {
    new$Sample_volume_uL <- rep(as.numeric(default_volume), length(ids))
  }

  if (!is.null(current) && nrow(current) > 0) {
    idx <- match(ids, current$SampleID)
    keep <- !is.na(idx)
    new$Dilution_factor[keep] <- as.character(
      current$Dilution_factor[idx[keep]]
    )
    if (with_volume && "Sample_volume_uL" %in% names(current)) {
      new$Sample_volume_uL[keep] <- to_numeric(
        current$Sample_volume_uL[idx[keep]]
      )
    }
  }

  new
}


# Parsed version of the sample table, with a status per SampleID.
check_sample_table <- function(sample_table) {

  with_volume <- "Sample_volume_uL" %in% names(sample_table)
  factor <- parse_dilution(sample_table$Dilution_factor)

  out <- data.frame(
    SampleID = sample_table$SampleID,
    `Dilution factor (entered)` = as.character(sample_table$Dilution_factor),
    `Dilution factor used` = factor,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  status <- ifelse(is.na(factor) | factor < 1, "Invalid dilution factor", "OK")

  if (with_volume) {
    volume <- to_numeric(sample_table$Sample_volume_uL)
    out[["Sample volume (\u00b5L)"]] <- volume
    status <- ifelse(
      status == "OK" & (is.na(volume) | volume <= 0),
      "Invalid sample volume",
      status
    )
  }

  out$Status <- status
  integerize_whole(out)
}


# Stops with an explicit message if a SampleID of the sample plate
# has no valid entry; returns the checked table otherwise.
validate_sample_table <- function(sample_table, sample_ids) {

  if (is.null(sample_table) || nrow(sample_table) == 0) {
    stop(
      "The sample table (dilution factors) is empty. Complete it in ",
      "tab 01. Plate Layout."
    )
  }

  checked <- check_sample_table(sample_table)

  missing_ids <- setdiff(sample_ids, checked$SampleID)

  if (length(missing_ids) > 0) {
    stop(
      "No dilution factor was found for: ",
      paste(missing_ids, collapse = ", "),
      ". Complete the sample table (tab 01. Plate Layout)."
    )
  }

  invalid <- checked |>
    filter(SampleID %in% sample_ids, Status != "OK")

  if (nrow(invalid) > 0) {
    stop(
      "Invalid entries in the sample table (tab 01. Plate Layout): ",
      paste0(invalid$SampleID, " (", invalid$Status, ")", collapse = ", "),
      ". Dilution factor: e.g., 16 or 1/16 (1 = no dilution)",
      if ("Sample volume (\u00b5L)" %in% names(checked)) "; sample volume in \u00b5L (> 0)" else "",
      "."
    )
  }

  checked
}


# UI block of the sample table (tab 01 of a module).
# 'prefix' is the id prefix of the module ("" inside a Shiny module,
# whose ids are namespaced by ns()).
sample_table_ui <- function(
    ns_prefix,
    with_volume = TRUE,
    default_volume = NA_real_,
    volume_help = NULL
) {

  tagList(
    h2(if (with_volume) "Sample dilution factors and volumes" else "Sample dilution factors"),

    p(
      "The table below is filled automatically with the SampleIDs of the ",
      "plate(s). For each sample, enter:"
    ),

    tags$ul(
      tags$li(
        strong("Dilution_factor: "),
        "dilution of the extract in buffer before the assay, entered as ",
        code("16"), " or ", code("1/16"),
        " (both mean a 16-fold dilution, i.e., the result is multiplied by 16); ",
        code("1"), " = no dilution."
      ),
      if (with_volume) {
        tags$li(
          strong("Sample_volume_uL: "),
          "volume of (diluted) extract loaded in the well, in \u00b5L.",
          volume_help
        )
      }
    ),

    if (with_volume) {
      fluidRow(
        column(
          4,
          numericInput(
            paste0(ns_prefix, "default_sample_volume"),
            "Default sample volume in the well (\u00b5L)",
            value = default_volume,
            min = 0,
            step = 0.5
          )
        ),
        column(
          4,
          br(),
          actionButton(
            paste0(ns_prefix, "apply_default_volume"),
            "Apply default volume to all samples",
            class = "btn-apply"
          )
        )
      )
    },

    rHandsontableOutput(paste0(ns_prefix, "sample_table")),
    br(),
    uiOutput(paste0(ns_prefix, "sample_table_message"))
  )
}


# Server logic of the sample table. Works in a classic server
# (ids prefixed, e.g., "sod_") and inside a Shiny module (prefix "").
#   ids_reactive : reactive returning the SampleIDs of the sample plate
#   on_change    : called when an entry is edited by the user
# Returns the reactiveVal holding the table.
sample_table_server <- function(
    input,
    output,
    prefix,
    ids_reactive,
    with_volume = TRUE,
    on_change = function() invisible(NULL),
    initial = NULL
) {

  id <- function(x) paste0(prefix, x)

  ids_store <- reactiveVal(character(0))
  # 'initial' (example mode): values used for the SampleIDs it contains
  data_store <- reactiveVal(if (is.null(initial)) empty_sample_table(with_volume) else initial)
  render_tick <- reactiveVal(0)

  observe({
    ids <- ids_reactive()
    if (!identical(ids, isolate(ids_store()))) {
      data_store(
        merge_sample_table(
          isolate(data_store()),
          ids,
          with_volume = with_volume,
          default_volume = if (with_volume) isolate(input[[id("default_sample_volume")]]) else NA_real_
        )
      )
      ids_store(ids)
    }
  })

  output[[id("sample_table")]] <- renderRHandsontable({
    ids <- ids_store()
    render_tick()
    req(length(ids) > 0)

    df <- isolate(data_store())

    # Height large enough to show every row (no internal scroll bar,
    # except for very long tables) and overflow visible: avoids the
    # double scroll bars of the widget container.
    hot <- rhandsontable(
      df,
      rowHeaders = NULL,
      height = min(800, 40 + 24 * (nrow(df) + 1))
    ) |>
      hot_table(stretchH = "all", overflow = "visible") |>
      hot_col("SampleID", readOnly = TRUE) |>
      hot_col("Dilution_factor", type = "text")

    if (with_volume) {
      # whole volumes without decimals (10, not 10.00); 2.5 stays 2.5
      hot <- hot |> hot_col("Sample_volume_uL", type = "numeric", format = "0.[00]")
    }

    hot
  })

  observeEvent(input[[id("sample_table")]], {
    df <- hot_to_r(input[[id("sample_table")]])

    if (is.null(df)) {
      return()
    }

    # Pasting a column longer than the table adds rows at the bottom:
    # they are ignored.
    n_ids <- length(ids_store())
    extra_rows <- nrow(df) > n_ids
    if (extra_rows) {
      df <- df[seq_len(n_ids), , drop = FALSE]
    }

    if (!identical(as.character(df$SampleID), ids_store())) {
      return()
    }

    if (extra_rows) {
      on.exit(render_tick(isolate(render_tick()) + 1), add = TRUE)
    }

    current <- data_store()
    new_factors <- as.character(df$Dilution_factor)
    new_factors[is.na(new_factors)] <- ""
    changed <- !identical(new_factors, as.character(current$Dilution_factor))
    current$Dilution_factor <- new_factors

    if (with_volume) {
      new_volumes <- to_numeric(df$Sample_volume_uL)
      changed <- changed ||
        !identical(new_volumes, to_numeric(current$Sample_volume_uL))
      current$Sample_volume_uL <- new_volumes
    }

    if (!changed) {
      return()
    }

    data_store(current)
    on_change()
  })

  if (with_volume) {
    observeEvent(input[[id("apply_default_volume")]], {
      current <- data_store()
      volume <- input[[id("default_sample_volume")]]

      if (nrow(current) == 0) {
        showNotification("No sample names on the plate(s) yet.", type = "warning")
        return()
      }

      if (is.null(volume) || is.na(volume) || volume <= 0) {
        showNotification("The default sample volume must be greater than zero.", type = "error")
        return()
      }

      current$Sample_volume_uL <- rep(volume, nrow(current))
      data_store(current)
      render_tick(render_tick() + 1)
      on_change()

      showNotification(
        paste0("Sample volume set to ", volume, " \u00b5L for all samples."),
        type = "message"
      )
    })
  }

  output[[id("sample_table_message")]] <- renderUI({
    if (length(ids_store()) == 0) {
      return(
        p(em("The table appears once sample names have been entered on the plate(s)."))
      )
    }

    checked <- check_sample_table(data_store())
    invalid <- checked[checked$Status != "OK", , drop = FALSE]

    if (nrow(invalid) > 0) {
      div(
        class = "warning-text",
        paste0(
          "Invalid entries: ",
          paste0(
            invalid$SampleID, " (", invalid$Status, ": '",
            invalid$`Dilution factor (entered)`, "')",
            collapse = ", "
          ),
          ". Dilution factor: e.g., 16 or 1/16 (1 = no dilution)",
          if (with_volume) "; sample volume in \u00b5L (> 0)" else "",
          "."
        )
      )
    } else {
      div(
        class = "success-text",
        if (with_volume) {
          "All dilution factors and sample volumes are valid."
        } else {
          "All dilution factors are valid."
        }
      )
    }
  })

  data_store
}


## Protein concentrations for the normalization of the other modules -------
# modules (specific activities, LOOH per mg of protein)
# Two sources:
#   - "file": a protein file, i.e., the Excel workbook exported by the
#     Proteins module (sheet 'Mean Results') or any table with a
#     'SampleID' column and a protein concentration column (mg/mL);
#   - "tab" : the mean results of the Proteins module of this session.
# Protein concentrations must be those of the pure (undiluted)
# extract: the Proteins module applies the dilution factors itself.

PROTEIN_SOURCE_CHOICES <- c(
  "Import a protein file (Excel workbook exported by the Proteins module, or any table with SampleID and protein concentration in mg/mL)" = "file",
  "Use the results of the Proteins module of this session" = "tab"
)

PROTEIN_VALUE_COLUMN <- "Protein concentration (mg/mL)"


protein_column_key <- function(x) {
  gsub("[^a-z0-9]", "", tolower(x))
}


# Looks for the SampleID and protein columns of one table.
# Returns NULL if the table is not a protein table.
protein_parse_table <- function(df, origin) {

  if (!is.data.frame(df) || nrow(df) == 0 || ncol(df) < 2) {
    return(NULL)
  }

  names(df) <- trimws(as.character(names(df)))
  key <- protein_column_key(names(df))

  id_col <- which(key %in% c("sampleid", "sample"))[1]

  if (is.na(id_col)) {
    return(NULL)
  }

  priority <- c(
    "meanproteinconcentrationmgml",
    "proteinconcentrationmgml",
    "meanproteinconcentration",
    "proteinconcentration",
    "proteins",
    "protein"
  )

  prot_col <- NA_integer_
  for (k in priority) {
    hit <- which(key == k)
    if (length(hit) > 0) {
      prot_col <- hit[1]
      break
    }
  }

  if (is.na(prot_col)) {
    hit <- which(
      str_detect(key, "protein") &
        !str_detect(key, "^sd|^n|outside|dilution|read")
    )
    if (length(hit) > 0) prot_col <- hit[1]
  }

  if (is.na(prot_col)) {
    return(NULL)
  }

  ids <- clean_text(df[[id_col]])
  values <- to_numeric(df[[prot_col]])

  keep <- !is.na(ids)
  ids <- ids[keep]
  values <- values[keep]

  if (length(ids) == 0 || all(is.na(values))) {
    return(NULL)
  }

  notes <- character(0)

  duplicated_ids <- unique(ids[duplicated(ids)])
  if (length(duplicated_ids) > 0) {
    stop(
      "Duplicated SampleID(s) in the protein file (", origin, "): ",
      paste(duplicated_ids, collapse = ", "),
      ". The file must contain one mean protein concentration per sample."
    )
  }

  invalid <- !is.na(values) & values <= 0
  if (any(invalid)) {
    notes <- c(
      notes,
      paste0(
        "Negative or zero protein concentration(s) ignored for: ",
        paste(ids[invalid], collapse = ", "), "."
      )
    )
    values[invalid] <- NA_real_
  }

  out <- data.frame(SampleID = ids, stringsAsFactors = FALSE)
  out[[PROTEIN_VALUE_COLUMN]] <- values

  list(
    data = out,
    detail = paste0(origin, ", column '", names(df)[prot_col], "'"),
    notes = notes
  )
}


read_protein_file <- function(path, file_name) {

  ext <- tolower(tools::file_ext(file_name))
  tables <- list()

  if (ext %in% c("xlsx", "xls")) {
    sheets <- excel_sheets(path)
    first <- tolower(sheets) == "mean results"
    sheets <- c(sheets[first], sheets[!first])
    for (s in sheets) {
      tables[[paste0("sheet '", s, "'")]] <- as.data.frame(
        suppressMessages(
          read_excel(path, sheet = s, col_types = "text", .name_repair = "minimal")
        ),
        stringsAsFactors = FALSE
      )
    }
  } else if (ext %in% c("csv", "txt", "tsv")) {
    tables[["text file"]] <- stats_read_table(path, file_name)
  } else {
    stop("Unsupported file format. Use .xlsx, .xls, .csv or .txt.")
  }

  for (origin in names(tables)) {
    parsed <- protein_parse_table(tables[[origin]], origin)
    if (!is.null(parsed)) {
      parsed$file_name <- file_name
      return(parsed)
    }
  }

  stop(
    "No protein table was found in '", file_name, "'. The file must ",
    "contain a 'SampleID' column and a protein concentration column in ",
    "mg/mL (e.g., 'Mean protein concentration (mg/mL)', as in the 'Mean ",
    "Results' sheet exported by the Proteins module)."
  )
}


# UI block: choice of the protein source (step "Specific activity"
# or "LOOH concentration" of a module).
protein_source_ui <- function(ns_prefix) {
  tagList(
    radioButtons(
      paste0(ns_prefix, "protein_source"),
      "Source of the protein concentrations",
      choices = PROTEIN_SOURCE_CHOICES,
      selected = "file",
      width = "100%"
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'file'", paste0(ns_prefix, "protein_source")),
      fileInput(
        paste0(ns_prefix, "protein_file"),
        "Protein file (.xlsx, .xls, .csv, .txt)",
        accept = c(DATA_FILE_ACCEPT, ".tsv")
      )
    ),
    uiOutput(paste0(ns_prefix, "protein_source_status"))
  )
}


# Server logic of the protein source. Returns a reactive giving
#   list(ok = TRUE, data = <SampleID, Protein concentration (mg/mL)>,
#        label = <description of the source>, notes)
# or list(ok = FALSE, message = ...).
#   tab_means: reactive returning the mean protein concentrations of
#              the Proteins module (or NULL if not calculated).
protein_source_server <- function(input, output, prefix, tab_means) {

  id <- function(x) paste0(prefix, x)

  file_result <- reactive({
    f <- input[[id("protein_file")]]
    if (is.null(f)) return(NULL)
    tryCatch(
      read_protein_file(f$datapath, f$name),
      error = function(e) list(error = conditionMessage(e), file_name = f$name)
    )
  })

  resolved <- reactive({
    source <- input[[id("protein_source")]]
    if (is.null(source)) source <- "file"

    if (identical(source, "tab")) {
      tm <- tab_means()
      if (is.null(tm) || nrow(tm) == 0) {
        return(list(
          ok = FALSE,
          message = paste0(
            "No protein concentration results are available in the Proteins ",
            "module of this session. Complete tab 04. Protein Concentration of the ",
            "Proteins module, or import a protein file."
          )
        ))
      }
      return(list(
        ok = TRUE,
        data = tm,
        label = "Proteins module of this session (mean results of tab 04. Protein Concentration)",
        notes = character(0)
      ))
    }

    fr <- file_result()
    if (is.null(fr)) {
      return(list(
        ok = FALSE,
        message = "Import a protein file, or choose the Proteins module of this session as the source."
      ))
    }
    if (!is.null(fr$error)) {
      return(list(ok = FALSE, message = paste0("Protein file: ", fr$error)))
    }
    list(
      ok = TRUE,
      data = fr$data,
      label = paste0("Protein file '", fr$file_name, "' (", fr$detail, ")"),
      notes = fr$notes
    )
  })

  output[[id("protein_source_status")]] <- renderUI({
    r <- resolved()
    if (!isTRUE(r$ok)) {
      return(p(class = "warning-text", r$message))
    }
    tagList(
      p(
        class = "success-text",
        paste0(
          "Protein concentrations available for ", sum(!is.na(r$data[[PROTEIN_VALUE_COLUMN]])),
          " sample(s). Source: ", r$label, "."
        )
      ),
      lapply(r$notes, function(n) p(class = "warning-text", n))
    )
  })

  resolved
}


# Adds the protein concentrations to a table of mean results and
# lists the samples without a matching protein concentration.
attach_proteins <- function(mean_results, protein_source) {

  if (!isTRUE(protein_source$ok)) {
    stop(protein_source$message)
  }

  result <- mean_results |>
    left_join(protein_source$data, by = "SampleID")

  missing <- result$SampleID[is.na(result[[PROTEIN_VALUE_COLUMN]])]

  # Matching is exact (SampleID by SampleID). For the samples without
  # a match, similar names of the protein file (same name once case,
  # spaces, '_', '-' and '.' are ignored) are reported as hints, but
  # never matched automatically.
  simplify <- function(x) gsub("[[:space:]_.-]", "", tolower(x))
  prot_ids <- protein_source$data$SampleID
  hints <- character(0)
  for (m in missing) {
    near <- prot_ids[simplify(prot_ids) == simplify(m) & prot_ids != m]
    if (length(near) > 0) {
      hints <- c(hints, paste0("'", m, "' ~ '", paste(near, collapse = "', '"), "'"))
    }
  }

  list(
    data = result,
    missing = missing,
    hints = hints,
    unused = setdiff(prot_ids, result$SampleID)
  )
}


protein_status_message <- function(attached, protein_source, what) {
  if (length(attached$missing) > 0) {
    list(
      type = "warning",
      text = paste0(
        what, " calculated (protein source: ", protein_source$label, "). ",
        "No matching protein concentration was found for: ",
        paste(attached$missing, collapse = ", "),
        " (check that the SampleIDs are identical in both files).",
        if (length(attached$hints) > 0) {
          paste0(
            " Similar names found in the protein source (not matched ",
            "automatically): ", paste(attached$hints, collapse = "; "), "."
          )
        } else {
          ""
        }
      )
    )
  } else {
    list(
      type = "success",
      text = paste0(
        what, " calculated successfully (protein source: ",
        protein_source$label, ")."
      )
    )
  }
}


## Reading the data files (Excel or text) ---------------------------------
# Every import of the application accepts Excel files (.xlsx, .xls) and
# text files (.csv, .txt; separator: tab, semicolon or comma). A text
# file is read as a single sheet named "data".

DATA_FILE_EXTENSIONS <- c("csv", "txt", "xlsx", "xls")
DATA_FILE_ACCEPT <- paste0(".", DATA_FILE_EXTENSIONS)

# Sheets of a data file ("data" for a text file).
data_file_sheets <- function(path, ext = tools::file_ext(path)) {
  ext <- tolower(ext)
  if (ext %in% c("xlsx", "xls")) return(readxl::excel_sheets(path))
  if (ext %in% c("csv", "txt", "tsv")) return("data")
  stop("Unsupported file type '.", ext, "': use .csv, .txt, .xlsx or .xls.", call. = FALSE)
}

# Content of a sheet as a data frame of text, without header (empty
# cells = NA), as readxl::read_excel(col_names = FALSE, col_types = "text").
read_raw_sheet <- function(path, sheet = NULL, ext = tools::file_ext(path)) {
  ext <- tolower(ext)
  if (ext %in% c("xlsx", "xls")) {
    raw <- suppressMessages(readxl::read_excel(
      path, sheet = if (is.null(sheet)) 1 else sheet,
      col_names = FALSE, col_types = "text", .name_repair = "minimal"
    ))
    df <- as.data.frame(raw, stringsAsFactors = FALSE)
  } else if (ext %in% c("csv", "txt", "tsv")) {
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    lines <- sub("^\ufeff", "", lines)
    lines <- lines[nzchar(trimws(lines))]
    if (length(lines) == 0) stop("The file is empty.", call. = FALSE)
    # separator: tab or semicolon when every line (after the first one)
    # contains one (decimal commas are then possible), comma otherwise
    body <- lines[-1]
    if (length(body) == 0) body <- lines
    sep <- if (all(grepl("\t", body, fixed = TRUE))) "\t" else if (all(grepl(";", body, fixed = TRUE))) ";" else ","
    n_col <- max(lengths(strsplit(lines, sep, fixed = TRUE))) + 1
    df <- utils::read.table(
      text = lines, sep = sep, header = FALSE, quote = "\"", fill = TRUE,
      colClasses = "character", strip.white = TRUE, comment.char = "",
      blank.lines.skip = TRUE, col.names = paste0("V", seq_len(n_col))
    )
    df <- df[, colSums(!is.na(df) & df != "") > 0, drop = FALSE]
  } else {
    stop("Unsupported file type '.", ext, "': use .csv, .txt, .xlsx or .xls.", call. = FALSE)
  }
  df[] <- lapply(df, function(x) {
    x <- trimws(as.character(x))
    x[!is.na(x) & x == ""] <- NA
    x
  })
  names(df) <- paste0("...", seq_along(df))
  df
}


## Parameters that differ from the default values -------------------------
# Adds to an "Analysis Parameters" table the version of BEATOX, the default
# value of the parameters and a flag for those that were changed (Excel
# exports).
#   defaults: named list, Parameter -> default value

flag_defaults <- function(df, defaults) {
  # version of BEATOX used for the analysis (traceability), unless the
  # table already gives it
  if (!any(df$Parameter %in% c("Application", "Software"))) {
    df <- rbind(data.frame(Parameter = "Application", Value = APP_VERSION, stringsAsFactors = FALSE),
                df[, c("Parameter", "Value"), drop = FALSE])
  }
  norm <- function(x) {
    x <- gsub("\\s+", " ", trimws(as.character(x)))
    x <- gsub(" ?(min|%|\u00b5L|cm|points)$", "", x)
    x
  }
  same <- function(a, b) {
    a <- norm(a)
    b <- norm(b)
    na <- suppressWarnings(as.numeric(strsplit(a, " - ", fixed = TRUE)[[1]]))
    nb <- suppressWarnings(as.numeric(strsplit(b, " - ", fixed = TRUE)[[1]]))
    if (length(na) == length(nb) && !anyNA(na) && !anyNA(nb)) return(isTRUE(all.equal(na, nb)))
    identical(a, b)
  }
  def <- vapply(df$Parameter, function(p) {
    d <- defaults[[p]]
    if (is.null(d)) "" else paste(as.character(d), collapse = " - ")
  }, character(1))
  changed <- vapply(seq_len(nrow(df)), function(i) {
    if (!nzchar(def[i]) || identical(df$Value[i], "not calculated")) return("")
    if (same(df$Value[i], def[i])) "No" else "Yes"
  }, character(1))
  df$`Default value` <- unname(def)
  df$`Changed from default` <- changed
  df
}


## Units of the results of the modules ------------------------------------

UNITS_TABLE <- data.frame(
  Module = c("Proteins", "CAT activity", "SOD activity", "GST activity", "AChE activity", "LOOH"),
  `Result per volume of extract` = c(
    "Protein concentration (mg/mL)",
    "CAT activity (U/mL); 1 U = 1 \u00b5mol H\u2082O\u2082 decomposed/min",
    "SOD activity (U/mL); 1 U = 50% inhibition of the rate of NADH oxidation",
    "GST activity (nmol GS-DNB/min/mL)",
    "AChE activity (nmol ASCh/min/mL)",
    "LOOH (\u00b5M of TBH equivalents)"
  ),
  `Result normalized to protein content` = c(
    "-",
    "CAT specific activity (U/mg protein)",
    "SOD specific activity (U/mg protein)",
    "GST specific activity (nmol GS-DNB/min/mg protein)",
    "AChE specific activity (nmol ASCh/min/mg protein)",
    "LOOH (nmol TBH/mg protein)"
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Table of the units, for the user interface.
units_table_ui <- function() {
  tags$table(
    class = "table table-bordered parameter-table",
    tags$thead(tags$tr(lapply(names(UNITS_TABLE), tags$th))),
    tags$tbody(lapply(seq_len(nrow(UNITS_TABLE)), function(i) {
      tags$tr(lapply(UNITS_TABLE[i, ], function(v) tags$td(v)))
    }))
  )
}


## Negative results ----------------------------------------------------------
# Negative concentrations or activities (signal below the blank) have no
# biological meaning: they are flagged in the tables of the technical
# replicates (column Negative_value, rows highlighted) with a warning, so
# that the user can check the wells and remove them if needed.

flag_negative <- function(df, value_col) {
  if (is.null(df) || !value_col %in% names(df)) return(df)
  v <- suppressWarnings(as.numeric(df[[value_col]]))
  df$Negative_value <- ifelse(!is.na(v) & v < 0, "Yes", "No")
  df
}

style_negative <- function(dt, df) {
  if (is.null(df) || !"Negative_value" %in% names(df)) return(dt)
  dt |>
    formatStyle(
      "Negative_value", target = "row",
      backgroundColor = styleEqual("Yes", "#fde7d4"),
      color = styleEqual("Yes", "#8a3b00")
    ) |>
    formatStyle("Negative_value", fontWeight = styleEqual("Yes", "700"))
}

#   what : name of the result (e.g., "protein concentration")
negative_values_ui <- function(df, value_col, what) {
  if (is.null(df) || !value_col %in% names(df)) return(NULL)
  v <- suppressWarnings(as.numeric(df[[value_col]]))
  neg <- !is.na(v) & v < 0
  if (!any(neg)) return(NULL)
  ids <- if ("Well" %in% names(df)) paste0(df$Well[neg], " (", df$SampleID[neg], ")") else df$SampleID[neg]
  div(
    class = "warning-text",
    sum(neg), " technical replicate(s) have a negative ", what,
    " (highlighted in the table below, Negative_value = Yes): ", paste(ids, collapse = ", "), span(". ", .noWS = "before"),
    "A negative value means a signal lower than the blank and has no biological meaning: check these ",
    "wells (pipetting, bubbles, sample below the detection limit) and remove them if needed by selecting ",
    "the rows and clicking \"Remove selected technical replicates\"."
  )
}
