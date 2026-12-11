# Enzyme kinetics in microplates - shared calculation functions ===========
# Used by the AChE activity and GST activity modules (and, for the import
# of the kinetic readings, by the SOD activity module). These functions
# use the "enz_" prefix and do not depend on the assay: the settings of
# each assay are in fct_ache.R / fct_gst.R, the interfaces in
# ui_ache.R / ui_gst.R and the servers in server_ache.R / server_gst.R.

# Units of the activity and of the specific activity of an assay
# ("AChE" or "GST"), defined in ACHE_ASSAY / GST_ASSAY (activity_unit,
# specific_unit), e.g., "nmol GS-DNB/min/mL" for the GST activity.
enz_settings <- function(assay_name) {
  switch(assay_name, AChE = ACHE_ASSAY, GST = GST_ASSAY, NULL)
}
enz_activity_unit <- function(assay_name) {
  cfg <- enz_settings(assay_name)
  if (is.null(cfg)) "nmol/min/mL" else cfg$activity_unit
}
enz_specific_unit <- function(assay_name) {
  cfg <- enz_settings(assay_name)
  if (is.null(cfg)) "nmol/min/mg protein" else cfg$specific_unit
}


## Plate layout validation -------------------------------------------------
# Nomenclature: 'Blank' (at least one well, needed for the blank
# correction); every other name is a sample. Technical replicates
# share the same SampleID.

enz_sample_ids <- function(plate_long) {
  ids <- plate_long$SampleID
  unique(ids[!is.na(ids) & ids != "Blank"])
}


enz_validate_plate <- function(plate_long) {
  if (nrow(plate_long) != 96) {
    stop("The plate layout must contain exactly 96 wells.")
  }

  if (anyDuplicated(plate_long$Well)) {
    stop("Duplicate well coordinates were detected.")
  }

  assigned <- plate_long |>
    filter(!is.na(SampleID))

  if (nrow(assigned) == 0) {
    stop("No wells have been assigned.")
  }

  blank_wells <- assigned |>
    filter(SampleID == "Blank")

  sample_wells <- assigned |>
    filter(SampleID != "Blank")

  if (nrow(blank_wells) == 0) {
    stop(
      "The plate must contain at least one Blank well ",
      "(required for the blank correction)."
    )
  }

  if (nrow(sample_wells) == 0) {
    stop("The plate must contain at least one sample well.")
  }

  list(
    assigned_wells = nrow(assigned),
    blank_wells = nrow(blank_wells),
    sample_wells = nrow(sample_wells),
    distinct_samples = length(unique(sample_wells$SampleID))
  )
}


enz_print_plate_status <- function(validation) {
  if (is.null(validation)) {
    cat("Plate layout has not been validated yet.")
    return(invisible(NULL))
  }

  cat("Assigned wells:", validation$assigned_wells, "\n")
  cat("Blank wells:", validation$blank_wells, "\n")
  cat("Sample wells:", validation$sample_wells, "\n")
  cat("Distinct samples:", validation$distinct_samples, "\n")

  invisible(NULL)
}


## Microplate reader kinetic import ----------------------------------------

enz_find_absorbance_table <- function(file) {
  sheets <- data_file_sheets(file)

  candidates <- list()

  for (sheet in sheets) {
    raw <- suppressMessages(
      read_raw_sheet(file, sheet)
    )

    if (nrow(raw) == 0) {
      next
    }

    for (i in seq_len(nrow(raw))) {
      values <- tolower(
        trimws(
          as.character(unlist(raw[i, ], use.names = FALSE))
        )
      )

      # Varioskan export ("avg. time [s]"), or generic format: a column
      # whose header starts with "Time" and columns named after the
      # wells ("A01" or "A1")
      is_header <- any(str_detect(values, fixed("avg. time [s]")), na.rm = TRUE) ||
        (any(str_detect(values, "^time"), na.rm = TRUE) &&
          sum(!is.na(well_from_header(values))) >= 1)
      if (is_header) {
        candidates[[length(candidates) + 1]] <- list(
          sheet = sheet,
          header_row = i
        )

        break
      }
    }
  }

  if (length(candidates) == 0) {
    stop(
      "Could not find the kinetic table: the file must contain a time column ",
      "('avg. time [s]' in the Varioskan exports, or any header starting with ",
      "'Time', e.g., 'Time (s)' or 'Time (min)') and one column per well ",
      "('A01' or 'A1', or 'Abs (A01)')."
    )
  }

  # Prefer a sheet whose name contains "absorbance".
  absorbance_candidate <- candidates[
    str_detect(
      tolower(
        vapply(
          candidates,
          function(x) x$sheet,
          character(1)
        )
      ),
      "absorbance"
    )
  ]

  if (length(absorbance_candidate) > 0) {
    return(absorbance_candidate[[1]])
  }

  candidates[[1]]
}


# ignore_extra_wells = TRUE (used by the SOD module): wells measured
# in the file but absent from the layout are ignored instead of
# stopping the import (only missing layout wells are an error).
enz_import_varioskan <- function(
  file,
  plate_long,
  ignore_extra_wells = FALSE
) {
  table_info <- enz_find_absorbance_table(file)

  sheet <- table_info$sheet
  header_row <- table_info$header_row

  raw <- suppressMessages(
    read_raw_sheet(file, sheet)
  )

  headers <- as.character(
    unlist(
      raw[header_row, ],
      use.names = FALSE
    )
  )

  headers <- trimws(headers)

  time_column <- which(
    tolower(headers) == "avg. time [s]"
  )

  if (length(time_column) != 1) {
    time_column <- which(str_detect(tolower(headers), "^time"))[1]
    if (is.na(time_column)) time_column <- integer(0)
  }

  if (length(time_column) != 1) {
    stop("Could not identify the time column of the data file.")
  }

  # time unit: minutes when the header says so ("Time (min)"), seconds
  # otherwise; "h:mm:ss" values are converted
  time_in_minutes <- str_detect(tolower(headers[time_column]), "min")

  well_columns <- which(!is.na(well_from_header(headers)))
  well_columns <- setdiff(well_columns, time_column)

  if (length(well_columns) == 0) {
    stop(
      "No well coordinates were detected in the headers of the data file."
    )
  }

  well_names <- well_from_header(
    headers[well_columns]
  )

  if (anyDuplicated(well_names)) {
    stop(
      "Duplicate well coordinates were detected in the data file."
    )
  }

  data_start <- header_row + 1

  if (data_start > nrow(raw)) {
    stop("No absorbance data were found after the table header.")
  }

  data_raw <- raw[
    data_start:nrow(raw), ,
    drop = FALSE
  ]

  time_seconds <- parse_time_values(data_raw[[time_column]])
  if (time_in_minutes) time_seconds <- time_seconds * 60

  # Keep rows containing a valid time value.
  valid_rows <- !is.na(time_seconds)

  if (!any(valid_rows)) {
    stop("No valid kinetic time points were found.")
  }

  data_raw <- data_raw[valid_rows, , drop = FALSE]
  time_seconds <- time_seconds[valid_rows]

  # Convert seconds to minutes.
  time_minutes <- time_seconds / 60

  data_wide <- data.frame(
    Time_min = time_minutes,
    stringsAsFactors = FALSE
  )

  for (i in seq_along(well_columns)) {
    data_wide[[well_names[i]]] <- to_numeric(
      data_raw[[well_columns[i]]]
    )
  }

  data_long <- data_wide |>
    pivot_longer(
      cols = -Time_min,
      names_to = "Well",
      values_to = "Absorbance"
    ) |>
    mutate(
      Absorbance = to_numeric(Absorbance)
    ) |>
    left_join(
      plate_long,
      by = "Well"
    ) |>
    select(
      Well,
      SampleID,
      Time_min,
      Absorbance
    ) |>
    # One block per well, in chronological order, so that the long
    # format shows the kinetic time course of each well.
    arrange(
      well_rank(Well),
      Time_min
    )

  measured_wells <- sort(
    unique(data_long$Well)
  )

  layout_wells <- sort(
    plate_long |>
      filter(!is.na(SampleID)) |>
      pull(Well)
  )

  missing_from_file <- setdiff(
    layout_wells,
    measured_wells
  )

  not_in_layout <- setdiff(
    measured_wells,
    layout_wells
  )

  ignored_wells <- character(0)

  if (ignore_extra_wells) {
    if (length(missing_from_file) > 0) {
      stop(
        "Wells present in the layout but missing from the file: ",
        paste(missing_from_file, collapse = ", ")
      )
    }

    ignored_wells <- not_in_layout

    data_long <- data_long |>
      filter(Well %in% layout_wells)

    data_wide <- data_wide[
      ,
      c("Time_min", names(data_wide)[names(data_wide) %in% layout_wells]),
      drop = FALSE
    ]

    measured_wells <- sort(unique(data_long$Well))
    not_in_layout <- character(0)
  }

  if (
    length(missing_from_file) > 0 ||
      length(not_in_layout) > 0
  ) {
    message_missing <- paste(
      missing_from_file,
      collapse = ", "
    )

    message_extra <- paste(
      not_in_layout,
      collapse = ", "
    )

    stop(
      paste0(
        "Plate layout and measurements do not match.\n\n",
        "Wells present in the layout but missing from the file: ",
        ifelse(
          length(missing_from_file) == 0,
          "None",
          message_missing
        ),
        "\n",
        "Wells present in the data file but absent from the layout: ",
        ifelse(
          length(not_in_layout) == 0,
          "None",
          message_extra
        )
      )
    )
  }

  list(
    data_long = data_long,
    data_wide = data_wide,
    sheet = sheet,
    header_row = header_row,
    measured_wells = measured_wells,
    ignored_wells = ignored_wells
  )
}


## Automatic linear-region selection ---------------------------------------

enz_calculate_window_regression <- function(
  x,
  y,
  min_points = MIN_REGRESSION_POINTS
) {
  complete <- complete.cases(x, y)

  x <- x[complete]
  y <- y[complete]

  n <- length(x)

  if (is.null(min_points) || is.na(min_points)) {
    min_points <- MIN_REGRESSION_POINTS
  }
  min_points <- max(3L, as.integer(round(min_points)))

  if (n < min_points) {
    return(NULL)
  }

  # Every contiguous window from 'min_points' points to all available
  # points. Slope and R² of the least-squares line of every window are
  # obtained from cumulative sums (same values as lm(), without fitting
  # one model per window, which was slow for whole plates).
  px <- c(0, cumsum(x))
  py <- c(0, cumsum(y))
  pxx <- c(0, cumsum(x * x))
  pyy <- c(0, cumsum(y * y))
  pxy <- c(0, cumsum(x * y))

  grid <- expand.grid(Start = seq_len(n), N = min_points:n)
  grid <- grid[grid$Start + grid$N - 1 <= n, , drop = FALSE]
  start <- grid$Start
  end <- grid$Start + grid$N - 1
  k <- grid$N

  sx <- px[end + 1] - px[start]
  sy <- py[end + 1] - py[start]
  sxx <- pxx[end + 1] - pxx[start] - sx^2 / k
  syy <- pyy[end + 1] - pyy[start] - sy^2 / k
  sxy <- pxy[end + 1] - pxy[start] - sx * sy / k

  ok <- sxx > 1e-12 * pmax(1, abs(pxx[end + 1] - pxx[start]))
  slope <- ifelse(ok, sxy / sxx, NA_real_)
  r2 <- ifelse(ok & syy > 0, pmin(1, sxy^2 / (sxx * syy)), ifelse(ok, 0, NA_real_))

  keep <- !is.na(slope) & !is.na(r2)
  if (!any(keep)) {
    return(NULL)
  }

  candidates <- data.frame(
    Start = start[keep],
    End = end[keep],
    N = k[keep],
    Slope = slope[keep],
    R2 = r2[keep],
    stringsAsFactors = FALSE
  )

  ## Selection strategy of the linear region ---------------------------------
  # 1. Find the maximum R².
  # 2. Consider windows very close to the maximum R²
  # as equivalent.
  # 3. Among these, choose the longest window.
  # This avoids selecting 5 points systematically when a
  # longer region is almost equally linear.

  max_r2 <- max(
    candidates$R2,
    na.rm = TRUE
  )

  r2_tolerance <- 0.0005

  acceptable <- candidates |>
    filter(
      R2 >= max_r2 - r2_tolerance
    ) |>
    arrange(
      desc(N),
      desc(R2),
      Start
    )

  selected <- acceptable[1, ]

  selected
}


# Slope of every well over the regression window (see the common
# regression framework in utils_kinetics.R).
enz_calculate_regression <- function(
  data_long,
  r2_threshold = DEFAULT_R2_THRESHOLD,
  min_points = MIN_REGRESSION_POINTS,
  window_start = 0,
  window_end = Inf,
  automatic = FALSE
) {
  kinetic_check_window(window_start, window_end, min_points)
  d <- data_long[!is.na(data_long$SampleID), , drop = FALSE]
  if (nrow(d) == 0) {
    stop("No assigned wells are available for kinetic analysis.")
  }
  wells <- unique(d$Well)
  wells <- wells[order(well_rank(wells))]
  out <- lapply(wells, function(w) {
    g <- d[d$Well == w, , drop = FALSE]
    f <- kinetic_window_fit(g$Time_min, g$Absorbance, window_start, window_end, automatic, min_points)
    data.frame(
      Well = w, SampleID = g$SampleID[1],
      Slope = f$Slope, R2 = f$R2, N = f$N,
      Start_min = f$Start_min, End_min = f$End_min,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out$R2_OK <- kinetic_r2_ok(out$R2, out$SampleID, out$Slope, r2_threshold)
  out[, c("Well", "SampleID", "Slope", "R2", "R2_OK", "N", "Start_min", "End_min")]
}


## Blank correction --------------------------------------------------------

enz_blank_correction_one <- function(
  regression_data
) {
  blank_data <- regression_data |>
    filter(
      SampleID == "Blank"
    )

  if (nrow(blank_data) == 0) {
    stop(
      "At least one Blank well is required for blank correction."
    )
  }

  mean_blank_slope <- mean(
    blank_data$Slope,
    na.rm = TRUE
  )

  if (is.na(mean_blank_slope)) {
    stop(
      "Blank slopes could not be calculated."
    )
  }

  result <- regression_data |>
    mutate(
      Mean_Blank_Slope = mean_blank_slope,
      Corrected_Slope = ifelse(
        SampleID == "Blank",
        NA_real_,
        Slope - mean_blank_slope
      )
    )

  result
}


## Enzyme activity ---------------------------------------------------------
# Units (epsilon in mM-1 cm-1):
#   DeltaAbs/min / (epsilon x l)          -> mM/min = µmol/mL/min in the well
#   x V total / V sample                  -> µmol/min/mL of (diluted) extract
#   x 1000                                -> nmol/min/mL of (diluted) extract
#   x dilution factor                     -> nmol/min/mL of undiluted extract
# Specific activity = activity (nmol/min/mL) / [proteins] (mg/mL)
#                   -> nmol/min/mg protein
# The nmol are those of the product quantified (GS-DNB conjugate for the
# GST activity) or of the substrate hydrolyzed (acetylthiocholine, ASCh,
# for the AChE activity): see enz_activity_unit().

enz_calculate_enzyme_activity <- function(
  blank_data,
  total_volume_uL,
  extinction_coefficient_mM_inv_cm_inv,
  optical_path_cm,
  sample_table,
  assay_name = "Enzyme"
) {
  params <- c(total_volume_uL, extinction_coefficient_mM_inv_cm_inv, optical_path_cm)

  if (any(is.null(params)) || length(params) != 3 || anyNA(params) || any(params <= 0)) {
    stop(
      "The total volume, the molar extinction coefficient and the ",
      "optical path must all be greater than zero."
    )
  }

  sample_wells <- blank_data |>
    filter(SampleID != "Blank")

  if (nrow(sample_wells) == 0) {
    stop("No sample wells are available.")
  }

  checked <- validate_sample_table(sample_table, unique(sample_wells$SampleID))

  activity_col <- paste0(assay_name, " activity (", enz_activity_unit(assay_name), ")")
  diluted_col <- paste0("Activity - diluted extract (", enz_activity_unit(assay_name), ")")

  result <- sample_wells |>
    left_join(
      checked |>
        select(
          SampleID,
          all_of("Sample volume (\u00b5L)"),
          `Dilution factor` = `Dilution factor used`
        ),
      by = "SampleID"
    ) |>
    mutate(
      !!diluted_col :=
        Corrected_Slope / (extinction_coefficient_mM_inv_cm_inv * optical_path_cm) *
          (total_volume_uL / .data[["Sample volume (\u00b5L)"]]) * 1000,
      !!activity_col :=
        .data[[diluted_col]] * `Dilution factor`
    )

  result
}


## Technical replicate results ---------------------------------------------

enz_create_replicate_results <- function(activity_data, assay_name, r2_threshold) {
  activity_col <- paste0(assay_name, " activity (", enz_activity_unit(assay_name), ")")
  activity_data |>
    mutate(R2_OK = kinetic_r2_ok(R2, SampleID, Slope, r2_threshold)) |>
    select(
      Well, SampleID, Slope, R2, R2_OK, N, Corrected_Slope,
      all_of("Sample volume (\u00b5L)"),
      all_of(paste0("Activity - diluted extract (", enz_activity_unit(assay_name), ")")),
      `Dilution factor`,
      all_of(activity_col)
    ) |>
    arrange(SampleID, well_rank(Well))
}


## Mean results and specific activity --------------------------------------

enz_create_mean_results <- function(replicate_results, assay_name) {
  activity_col <- paste0(assay_name, " activity (", enz_activity_unit(assay_name), ")")
  x <- replicate_results[[activity_col]]
  replicate_results |>
    mutate(.value = x) |>
    group_by(SampleID) |>
    summarise(
      N_wells = sum(!is.na(.value)),
      .mean = ifelse(N_wells > 0, mean(.value, na.rm = TRUE), NA_real_),
      .sd = ifelse(N_wells > 1, sd(.value, na.rm = TRUE), NA_real_),
      .groups = "drop"
    ) |>
    rename(
      !!paste0("Mean ", activity_col) := .mean,
      !!paste0("SD ", activity_col) := .sd
    )
}


enz_calculate_specific_activity <- function(mean_results, protein_source, assay_name) {
  mean_col <- paste0("Mean ", assay_name, " activity (", enz_activity_unit(assay_name), ")")
  specific_col <- paste0(assay_name, " specific activity (", enz_specific_unit(assay_name), ")")
  attached <- attach_proteins(mean_results, protein_source)
  attached$data[[specific_col]] <-
    attached$data[[mean_col]] / attached$data[[PROTEIN_VALUE_COLUMN]]
  attached
}


# Blank correction of one or several plates: the mean Blank slope of
# each plate is subtracted from the slopes of the same plate.
enz_calculate_blank_correction <- function(regression_data) {
  plate_apply(regression_data, enz_blank_correction_one)
}

# Mean Blank slope of each plate, as text (one value per plate).
enz_blank_slope_text <- function(blank_data) {
  v <- tapply(blank_data$Mean_Blank_Slope, plate_of(blank_data$Well), function(x) x[1])
  if (length(v) == 1) {
    format_sig4(unname(v))
  } else {
    paste0("plate ", names(v), ": ", format_sig4(as.numeric(v)), collapse = "; ")
  }
}


# Kinetic of one well with the points selected for its regression (see
# plot_kinetic()).
enz_plot_kinetic <- function(data_long, regression, well, wavelength = NULL) {
  d <- data_long[data_long$Well == well, , drop = FALSE]
  d <- d[order(d$Time_min), , drop = FALSE]
  r <- if (is.null(regression)) NULL else regression[regression$Well == well, , drop = FALSE]
  has_reg <- !is.null(r) && nrow(r) == 1 && !is.na(r$Slope)
  plot_kinetic(
    d$Time_min, d$Absorbance, kinetic_used_points(d$Time_min, r),
    main = paste0(well, " (", d$SampleID[1], ")"),
    slope = if (has_reg) r$Slope else NA_real_,
    r2 = if (has_reg) r$R2 else NA_real_,
    ylab = if (is.null(wavelength)) "Absorbance" else paste0("Absorbance at ", wavelength, " nm")
  )
}

# Choices of the well to plot: assigned wells, labeled "P1-A01 (T1-I1)".
kinetic_well_choices <- function(data_long) {
  if (is.null(data_long)) return(character(0))
  d <- unique(data_long[!is.na(data_long$SampleID), c("Well", "SampleID")])
  d <- d[order(well_rank(d$Well)), , drop = FALSE]
  stats::setNames(d$Well, paste0(d$Well, " (", d$SampleID, ")"))
}
