# Visualization of the kinetics ===========================================
# Shared by the kinetic modules (Catalase, SOD, GST and AChE activities):
# kinetic of one well (or one cuvette) with the points used in the
# linear regression (filled) and the regression line.

## Plot -------------------------------------------------------------------

# time_min, absorbance: kinetic; used: logical, points of the regression;
# slope, r2: results of the regression (NA when not calculated yet).
plot_kinetic <- function(time_min, absorbance, used, main,
                         slope = NA_real_, r2 = NA_real_,
                         ylab = "Absorbance") {
  ok <- !is.na(time_min) & !is.na(absorbance)
  d <- data.frame(
    time = time_min[ok], abs = absorbance[ok],
    used = factor(ifelse(used[ok] %in% TRUE, "Points used in the regression", "Points not used"),
                  levels = c("Points used in the regression", "Points not used"))
  )
  # room for the results of the regression above the points
  rng <- range(d$abs)
  pad <- diff(rng) * 0.35 + 1e-6
  rising <- !is.na(slope) && slope > 0 ||
    is.na(slope) && nrow(d) > 1 && utils::tail(d$abs, 1) > d$abs[1]
  p <- ggplot2::ggplot(d, ggplot2::aes(time, abs)) +
    ggplot2::geom_point(ggplot2::aes(fill = used), shape = 21, colour = THEME_NAVBAR, size = gg_point(1.8), stroke = 1) +
    ggplot2::scale_fill_manual(values = c("Points used in the regression" = THEME_NAVBAR, "Points not used" = "white"),
                               drop = FALSE, name = NULL) +
    ggplot2::coord_cartesian(ylim = c(rng[1] - pad, rng[2] + pad)) +
    ggplot2::labs(title = main, x = "Time (min)", y = ylab) +
    beatox_theme_default() +
    ggplot2::theme(legend.position = "bottom")
  sel <- d$used == "Points used in the regression"
  if (any(sel) && !is.na(slope)) {
    x <- d$time[sel]
    y <- d$abs[sel]
    b0 <- mean(y) - slope * mean(x)
    p <- p +
      ggplot2::annotate("segment", x = min(x), xend = max(x), y = b0 + slope * min(x), yend = b0 + slope * max(x),
                        colour = THEME_PRIMARY, linewidth = gg_lw(3.5)) +
      gg_corner_text(paste0(
        "Slope = ", format_sig4(slope), " a.u./min\n",
        "R\u00b2 = ", sprintf("%.4f", r2), " (", sum(sel), " points, ",
        format(round(min(x), 2)), " to ", format(round(max(x), 2)), " min)"
      ), if (rising) "topleft" else "topright")
  }
  beatox_plot(p, hover_df(
    d$time, d$abs,
    paste0("Time: ", format(round(d$time, 3)), " min\nAbsorbance: ", format_sig4(d$abs))
  ))
}

## User interface and server ---------------------------------------------

# "Data visualization" block: choice of the well and plot.
kinetic_view_ui <- function(ns_prefix, id, what = "well", height = "520px") {
  tagList(
    h3("Data visualization"),
    p(em(paste0(
      "Click on a row of the table above, or choose the ", what, " below."
    ))),
    selectInput(paste0(ns_prefix, id, "_choice"), tools::toTitleCase(what), choices = character(0), width = "400px"),
    hover_plot_output(paste0(ns_prefix, id, "_plot"), height = height),
    figure_download_ui(paste0(ns_prefix, id, "_plot_dl"))
  )
}

# Server of the block.
#   choices  : reactive, named character vector (value = well or
#              measurement, name = label shown)
#   table_id : id of the DT table whose selected row is plotted
#   rows     : reactive, wells of the rows of that table
#   draw     : function(value) drawing the plot of one well
kinetic_view_server <- function(input, output, session, prefix, id, choices, table_id, rows, draw) {
  choice_id <- paste0(prefix, id, "_choice")
  plot_id <- paste0(prefix, id, "_plot")

  observeEvent(choices(), {
    ch <- choices()
    sel <- isolate(input[[choice_id]])
    if (is.null(sel) || !sel %in% ch) sel <- if (length(ch) > 0) ch[[1]] else character(0)
    updateSelectInput(session, choice_id, choices = ch, selected = sel)
  }, ignoreNULL = FALSE)

  observeEvent(input[[paste0(table_id, "_rows_selected")]], {
    r <- input[[paste0(table_id, "_rows_selected")]]
    v <- tryCatch(rows()[r[length(r)]], error = function(e) NULL)
    if (length(v) == 1 && !is.na(v)) updateSelectInput(session, choice_id, selected = v)
  })

  output[[plot_id]] <- renderPlot({
    v <- input[[choice_id]]
    req(v, nzchar(v))
    hover_capture(session, plot_id, draw(v))
  })
  hover_tooltip_server(input, output, session, plot_id)
  figure_download_server(
    input, output, paste0(plot_id, "_dl"),
    draw = function() {
      v <- input[[choice_id]]
      req(v, nzchar(v))
      draw(v)
    },
    file_stem = function() paste0("BEATOX_kinetics_", input[[choice_id]]),
    width = 9, height = 6.5
  )
}


## Common regression framework of the kinetic modules ----------------------
# Every kinetic module calculates its slopes in the same way:
#   1. a fixed regression window per assay (default: the reading of the
#      protocol), common to every well or measurement, so that all the
#      slopes are measured over the same time range;
#   2. optionally, the most linear part of that window is selected
#      automatically for each well (highest R², longest region when
#      several are equivalent), never outside the window;
#   3. the same R² alert (R² >= threshold), not
#      applied to the Blank;
#   4. the parameters used are recorded in the Excel export and the R
#      script.
# (The SOD module uses the same fixed window, without the automatic
# selection: its % inhibition is a ratio of slopes, which must all be
# measured over the same time range.)

# Checks the regression window and the minimum number of points.
kinetic_check_window <- function(window_start, window_end, min_points) {
  w <- c(window_start, window_end)
  if (length(w) != 2 || anyNA(w)) stop("Enter both the start and the end of the regression window.", call. = FALSE)
  if (w[2] <= w[1]) stop("The end of the regression window must be later than its start.", call. = FALSE)
  if (is.null(min_points) || length(min_points) != 1 || is.na(min_points) || min_points < 3 ||
      abs(min_points - round(min_points)) > 1e-9) {
    stop("The minimum number of points must be a whole number of at least 3.", call. = FALSE)
  }
  invisible(TRUE)
}

# Regression of one kinetic. The window goes from the kinetic point
# closest to its start to the point closest to its end (the times of
# the plate readers are rarely exact). Returns Slope (a.u./min), R2, N
# and the first and last times used.
kinetic_window_fit <- function(time_min, absorbance, window_start, window_end,
                               automatic = FALSE, min_points = MIN_REGRESSION_POINTS) {
  out <- list(Slope = NA_real_, R2 = NA_real_, N = 0L, Start_min = NA_real_, End_min = NA_real_)
  ok <- !is.na(time_min) & !is.na(absorbance)
  x <- time_min[ok]
  y <- absorbance[ok]
  o <- order(x)
  x <- x[o]
  y <- y[o]
  if (length(x) == 0) return(out)
  window_start <- max(window_start, min(x))
  window_end <- min(window_end, max(x))
  i1 <- which.min(abs(x - window_start))
  i2 <- which.min(abs(x - window_end))
  if (i2 < i1) return(out)
  x <- x[i1:i2]
  y <- y[i1:i2]
  min_points <- max(3L, as.integer(round(min_points)))
  if (length(x) < min_points) return(out)
  if (isTRUE(automatic)) {
    sel <- enz_calculate_window_regression(x, y, min_points = min_points)
    if (is.null(sel)) return(out)
    x <- x[sel$Start:sel$End]
    y <- y[sel$Start:sel$End]
  }
  if (length(unique(x)) < 2) return(out)
  fit <- stats::lm(y ~ x)
  out$Slope <- unname(stats::coef(fit)[2])
  out$R2 <- suppressWarnings(summary(fit)$r.squared)
  out$N <- length(x)
  out$Start_min <- min(x)
  out$End_min <- max(x)
  out
}

# R² alert: the threshold is not applied to the Blank (slope close to
# zero, hence a low R² even for a correct measurement).
kinetic_r2_ok <- function(r2, sample_id, slope, threshold, exempt = "Blank") {
  r2_ok(r2, threshold) | (sample_id %in% exempt & !is.na(slope))
}

# Points of a kinetic used in its regression (time range Start_min-End_min).
kinetic_used_points <- function(time_min, reg_row) {
  if (is.null(reg_row) || nrow(reg_row) != 1 || is.na(reg_row$Start_min)) return(rep(FALSE, length(time_min)))
  !is.na(time_min) & time_min >= reg_row$Start_min - 1e-9 & time_min <= reg_row$End_min + 1e-9
}

# Block of the regression parameters (window, automatic selection,
# minimum number of points, R² threshold), shared by the kinetic modules.
#   what : "well" or "measurement"
regression_parameters_ui <- function(ns_prefix, window_start, window_end, what = "well",
                                     reading = NULL) {
  tagList(
    div(
      class = "formula-box",
      h3("Regression parameters"),
      tags$ul(
        tags$li(paste0(
          "The slope is calculated with the kinetic points of the regression window ",
          "(default: from ", window_start, " to ", window_end, " min",
          if (!is.null(reading)) paste0(", ", reading) else "", "). The same window is used for every ",
          what, ", so that all the slopes are measured over the same time range."
        )),
        tags$li(paste0(
          "Optionally, the most linear part of the window can be selected ",
          "automatically for each ", what, " (the region with the highest R\u00b2; when several regions ",
          "have very similar R\u00b2 values, the longest one is chosen)."
        ))
      ),
      p(strong("N"), " = number of kinetic points used in the regression; ",
        strong("Start_min"), " and ", strong("End_min"), " = first and last time points used.")
    ),
    fluidRow(
      column(3, numericInput(paste0(ns_prefix, "window_start"), "Start of the window (min)", value = window_start, min = 0, step = 0.25)),
      column(3, numericInput(paste0(ns_prefix, "window_end"), "End of the window (min)", value = window_end, min = 0, step = 0.25)),
      column(3, numericInput(paste0(ns_prefix, "min_points"), "Minimum number of points", value = MIN_REGRESSION_POINTS, min = 3, step = 1)),
      column(3, numericInput(paste0(ns_prefix, "r2_threshold"), "R\u00b2 threshold", value = DEFAULT_R2_THRESHOLD, min = 0, max = 1, step = 0.01))
    ),
    checkboxInput(
      paste0(ns_prefix, "automatic"),
      "Automatically select the most linear part of the window",
      value = FALSE
    ),
    p(em(R2_RULE_TEXT))
  )
}
