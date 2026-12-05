# Catalase activity - calculation functions ================================
# (Claiborne, 1985). The decomposition of H2O2 by catalase is followed at
# 240 nm in a spectrophotometer cuvette: each measurement (one sample in
# one cuvette) gives one kinetic (absorbance against time). There is no
# plate layout: the measurements are named after the files (one file per
# measurement) or after the columns of a combined file (one column per
# measurement), and the operator gives the SampleID, the volume of
# extract and the dilution factor of each measurement.
# A measurement whose SampleID is "Blank" (cuvette without extract) is
# required for the blank correction; several measurements with the same
# SampleID are technical replicates.


# Default parameters of the laboratory protocol.
CAT_DEFAULTS <- list(
  epsilon = 43.6,       # molar extinction coefficient of H2O2 at 240 nm (M-1 cm-1)
  path = 1,             # optical path of the cuvette (cm)
  total_volume = 500,   # final volume in the cuvette (µL)
  sample_volume = 5,    # volume of extract (µL); H2O2 solution: q.s.p.
  window_start = 0,     # regression window (min)
  window_end = 1,
  min_points = MIN_REGRESSION_POINTS
)

# Absorbance expected at the start of the kinetic (laboratory protocol).
CAT_INITIAL_ABS_RANGE <- c(0.8, 1.0)

CAT_ACTIVITY_UNIT <- "U/mL"
CAT_SPECIFIC_UNIT <- "U/mg proteins"
CAT_ACTIVITY_COL <- paste0("CAT activity (", CAT_ACTIVITY_UNIT, ")")
CAT_RATE_COL <- "\u0394[H2O2]/\u0394t (mM/min)"
CAT_SPECIFIC_COL <- paste0("CAT specific activity (", CAT_SPECIFIC_UNIT, ")")

# Accepted file extensions for the spectrophotometer exports.
CAT_FILE_EXTENSIONS <- c("csv", "txt", "xlsx", "xls")


## Reading the spectrophotometer exports -----------------------------------

# Raw content of a file as a character matrix (no header).
cat_read_raw <- function(path, sheet = NULL, file_name = basename(path)) {
  ext <- tolower(tools::file_ext(file_name))
  if (!ext %in% CAT_FILE_EXTENSIONS) {
    stop("Unsupported file type '.", ext, "' (", file_name, "): use .csv, .txt, .xlsx or .xls.", call. = FALSE)
  }
  m <- as.matrix(read_raw_sheet(path, sheet, ext = ext))
  dimnames(m) <- NULL
  m[!is.na(m)] <- trimws(m[!is.na(m)])
  m[!is.na(m) & m == ""] <- NA
  m
}

# Name of a measurement written by the spectrophotometer software
# ("C4 1-11 5UL,TMC", "BLANK.TMC" ...): method suffix removed.
cat_clean_name <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("[,.;]\\s*TMC$", "", x, ignore.case = TRUE)
  trimws(x)
}

# Kinetic table(s) of a raw matrix. The header row is the first row whose
# first non-empty cell starts with "Time" (e.g., "Time/s", "Time (min)");
# every other non-empty column of that row is a measurement. The names
# of the measurements are taken from the row above the header (combined
# file), otherwise from the header cells, otherwise 'default_name'.
cat_parse_raw <- function(m, default_name = NULL, file_name = "file") {
  first_cell <- apply(m, 1, function(r) {
    r <- r[!is.na(r)]
    if (length(r) == 0) "" else r[1]
  })
  header_row <- which(grepl("^time", first_cell, ignore.case = TRUE))[1]
  if (is.na(header_row)) {
    stop(
      "No time column found in ", file_name, ": the header of the time column ",
      "must start with 'Time' (e.g., 'Time/s').", call. = FALSE
    )
  }
  header <- m[header_row, ]
  time_col <- which(!is.na(header) & grepl("^time", header, ignore.case = TRUE))[1]
  time_header <- header[time_col]
  data <- m[seq_len(nrow(m)) > header_row, , drop = FALSE]
  time <- to_numeric(data[, time_col])
  keep <- !is.na(time)
  if (!any(keep)) stop("No time values found in ", file_name, ".", call. = FALSE)
  data <- data[keep, , drop = FALSE]
  time <- time[keep]
  in_minutes <- grepl("min", time_header, ignore.case = TRUE)
  time_s <- if (in_minutes) time * 60 else time

  value_cols <- setdiff(which(!is.na(header) | colSums(!is.na(data)) > 0), time_col)
  value_cols <- value_cols[colSums(!is.na(matrix(to_numeric(data[, value_cols]), nrow = nrow(data)))) > 0]
  if (length(value_cols) == 0) stop("No absorbance values found in ", file_name, ".", call. = FALSE)

  above <- if (header_row > 1) m[header_row - 1, value_cols] else rep(NA, length(value_cols))
  cells <- header[value_cols]
  generic <- is.na(cells) | grepl("^(abs|absorbance|a|od|a240|abs240)\\b", cells, ignore.case = TRUE)
  names_out <- ifelse(!is.na(above), above, ifelse(!generic, cells, NA))
  if (length(value_cols) == 1 && !is.null(default_name)) names_out <- default_name
  if (anyNA(names_out)) {
    stop(
      "The name of some measurements could not be found in ", file_name,
      ": write the sample names in the row above the 'Time' / 'Abs' header.",
      call. = FALSE
    )
  }
  names_out <- cat_clean_name(names_out)

  do.call(rbind, lapply(seq_along(value_cols), function(j) {
    data.frame(
      Measurement = names_out[j],
      Time_s = time_s,
      Absorbance = to_numeric(data[, value_cols[j]]),
      stringsAsFactors = FALSE
    )
  }))
}

# Unique names: "x", "x (2)", "x (3)"...
cat_make_unique <- function(x) {
  out <- x
  for (v in unique(x[duplicated(x)])) {
    i <- which(x == v)
    out[i[-1]] <- paste0(v, " (", seq_along(i[-1]) + 1, ")")
  }
  out
}

# Common output of the imports.
cat_import_result <- function(long, source, files, sheet = NULL, ignored = character(0)) {
  long <- long[!is.na(long$Absorbance), , drop = FALSE]
  long$Time_min <- long$Time_s / 60
  long <- long[order(match(long$Measurement, unique(long$Measurement)), long$Time_s), , drop = FALSE]
  rownames(long) <- NULL
  meas <- unique(long$Measurement)
  wide <- tidyr::pivot_wider(
    long[, c("Measurement", "Time_s", "Absorbance")],
    names_from = "Measurement", values_from = "Absorbance"
  )
  wide <- as.data.frame(wide[order(wide$Time_s), , drop = FALSE], check.names = FALSE)
  names(wide)[1] <- "Time (s)"
  list(
    data_long = long[, c("Measurement", "Time_s", "Time_min", "Absorbance")],
    data_wide = wide,
    measurements = meas,
    n_points = as.integer(table(factor(long$Measurement, levels = meas))),
    source = source,
    files = files,
    sheet = sheet,
    ignored = ignored
  )
}

#' Import of the catalase kinetics: one file per measurement
#'
#' @param paths Paths of the files (spectrophotometer exports, .csv, .txt,
#'   .xlsx or .xls), one file per measurement.
#' @param names Names of the files (default: `basename(paths)`); the name
#'   of each measurement is the file name without its extension.
#' @return A list with the kinetics in long and wide formats.
#' @noRd
cat_import_files <- function(paths, names = basename(paths)) {
  if (length(paths) == 0) stop("No file selected.", call. = FALSE)
  ext <- tolower(tools::file_ext(names))
  ignored <- names[!ext %in% CAT_FILE_EXTENSIONS]
  ok <- ext %in% CAT_FILE_EXTENSIONS
  if (!any(ok)) stop("None of the selected files is a .csv, .txt, .xlsx or .xls file.", call. = FALSE)
  paths <- paths[ok]
  names <- names[ok]
  meas <- cat_make_unique(cat_clean_name(tools::file_path_sans_ext(names)))
  long <- do.call(rbind, lapply(seq_along(paths), function(i) {
    d <- cat_parse_raw(cat_read_raw(paths[i], file_name = names[i]), default_name = meas[i], file_name = names[i])
    if (length(unique(d$Measurement)) > 1) {
      d$Measurement <- paste0(meas[i], " - ", d$Measurement)
    }
    d
  }))
  cat_import_result(long, "files", names, ignored = ignored)
}

#' Import of the catalase kinetics: one file with all the measurements
#'
#' @param path Path of the file (.xlsx, .xls, .csv or .txt): a time column
#'   ("Time/s") and one absorbance column per measurement, the names of the
#'   measurements being written in the row above the header.
#' @param sheet Sheet of an Excel file (default: the first one).
#' @param file_name Name of the file (when `path` is a temporary file).
#' @noRd
cat_import_combined <- function(path, sheet = NULL, file_name = basename(path)) {
  m <- cat_read_raw(path, sheet = sheet, file_name = file_name)
  long <- cat_parse_raw(m, default_name = NULL, file_name = file_name)
  dup <- unique(long$Measurement[duplicated(long[, c("Measurement", "Time_s")])])
  if (length(dup) > 0) {
    stop("Several columns have the same name in ", file_name, ": ", paste(dup, collapse = ", "), ".", call. = FALSE)
  }
  cat_import_result(long, "combined", file_name, sheet = sheet)
}


## Measurement table (SampleID, volume, dilution of each cuvette) ---------

# Volume of extract written in the name of a measurement ("C4 1-13 10UL",
# "T1-I1 5 uL", "CTL_2_5µL"): value in µL, NA when there is none.
CAT_VOLUME_PATTERN <- "[ _-]*([0-9]+([.,][0-9]+)?) ?(u|\u00b5|\u03bc)l\\b"

cat_volume_in_name <- function(x) {
  m <- regmatches(x, regexec(CAT_VOLUME_PATTERN, x, ignore.case = TRUE, perl = TRUE))
  vapply(m, function(v) if (length(v) > 1) to_numeric(v[2]) else NA_real_, numeric(1))
}

# Default table. SampleID = name of the measurement, without the volume
# of extract when it is written in the name ("C4 1-13 10UL" -> SampleID
# "C4 1-13", volume 10 µL; the measurements of the same extract with two
# volumes are then technical replicates); "Blank" for the measurements
# named "Blank" followed or not by a number ("Blank 1", "Blank_2"), since
# two files cannot have the same name. Every entry can be changed by the
# operator.
cat_default_measurement_table <- function(measurements, sample_volume = CAT_DEFAULTS$sample_volume) {
  ids <- cat_clean_name(measurements)
  vol <- cat_volume_in_name(ids)
  ids <- ifelse(is.na(vol), ids, trimws(sub(CAT_VOLUME_PATTERN, "", ids, ignore.case = TRUE, perl = TRUE)))
  ids[!nzchar(ids)] <- cat_clean_name(measurements)[!nzchar(ids)]
  ids[grepl("^Blank([ _-]*\\(?[0-9]+\\)?)?$", ids)] <- "Blank"
  vol[is.na(vol)] <- as.numeric(sample_volume)
  data.frame(
    Measurement = measurements,
    SampleID = ids,
    Sample_volume_uL = vol,
    Dilution_factor = rep("1", length(measurements)),
    stringsAsFactors = FALSE
  )
}

# Keeps the entries of 'current' for the measurements still present.
cat_merge_measurement_table <- function(current, measurements, sample_volume) {
  new <- cat_default_measurement_table(measurements, sample_volume)
  if (!is.null(current) && nrow(current) > 0) {
    i <- match(new$Measurement, current$Measurement)
    k <- !is.na(i)
    new$SampleID[k] <- current$SampleID[i[k]]
    new$Sample_volume_uL[k] <- to_numeric(current$Sample_volume_uL[i[k]])
    new$Dilution_factor[k] <- as.character(current$Dilution_factor[i[k]])
  }
  new
}

# Status of each row of the measurement table.
cat_check_measurement_table <- function(tab, total_volume = CAT_DEFAULTS$total_volume) {
  vol <- to_numeric(tab$Sample_volume_uL)
  dil <- parse_dilution(tab$Dilution_factor)
  id <- clean_text(tab$SampleID)
  blank <- !is.na(id) & id == "Blank"
  tv <- if (is.null(total_volume) || length(total_volume) == 0 || is.na(total_volume)) Inf else total_volume
  status <- ifelse(is.na(id), "Missing SampleID",
    ifelse(!blank & (is.na(vol) | vol <= 0), "Invalid sample volume",
      ifelse(!is.na(vol) & vol >= tv,
        "Sample volume >= total volume",
        ifelse(!blank & (is.na(dil) | dil < 1), "Invalid dilution factor", "OK")
      )
    )
  )
  out <- data.frame(
    Measurement = tab$Measurement,
    SampleID = id,
    Sample_volume = vol,
    Buffer_volume = if (is.null(total_volume) || is.na(total_volume)) NA_real_ else total_volume - vol,
    `Dilution factor (entered)` = as.character(tab$Dilution_factor),
    `Dilution factor used` = dil,
    Status = status,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  names(out)[3:4] <- c("Sample volume (\u00b5L)", "Buffer volume (\u00b5L)")
  out
}

# Stops with an explicit message when the table cannot be used.
cat_validate_measurement_table <- function(tab, measurements, total_volume) {
  if (is.null(total_volume) || is.na(total_volume) || total_volume <= 0) {
    stop("The total volume in the cuvette must be greater than zero.", call. = FALSE)
  }
  missing <- setdiff(measurements, tab$Measurement)
  if (length(missing) > 0) stop("No entry in the measurement table for: ", paste(missing, collapse = ", "), ".", call. = FALSE)
  chk <- cat_check_measurement_table(tab[tab$Measurement %in% measurements, , drop = FALSE], total_volume)
  bad <- chk[chk$Status != "OK", , drop = FALSE]
  if (nrow(bad) > 0) {
    stop(
      "Invalid entries in the measurement table: ",
      paste0(bad$Measurement, " (", bad$Status, ")", collapse = ", "), ".",
      call. = FALSE
    )
  }
  if (!any(chk$SampleID == "Blank")) {
    stop(
      "At least one measurement must have the SampleID 'Blank' (cuvette without ",
      "extract), required for the blank correction.", call. = FALSE
    )
  }
  if (!any(chk$SampleID != "Blank")) stop("At least one sample measurement is needed.", call. = FALSE)
  chk
}


## Linear regression of each measurement ---------------------------------
# Common regression framework of the kinetic modules (utils_kinetics.R):
# fixed window (default: the first minute), optional automatic selection
# of the most linear part of the window, R² threshold not applied to the
# Blank.

cat_calculate_regression <- function(data_long, measurement_table,
                                     window_start = CAT_DEFAULTS$window_start,
                                     window_end = CAT_DEFAULTS$window_end,
                                     automatic = FALSE,
                                     min_points = CAT_DEFAULTS$min_points,
                                     r2_threshold = DEFAULT_R2_THRESHOLD) {
  kinetic_check_window(window_start, window_end, min_points)
  meas <- unique(data_long$Measurement)
  ids <- measurement_table$SampleID[match(meas, measurement_table$Measurement)]
  out <- lapply(seq_along(meas), function(i) {
    d <- data_long[data_long$Measurement == meas[i], , drop = FALSE]
    d <- d[order(d$Time_min), , drop = FALSE]
    f <- kinetic_window_fit(d$Time_min, d$Absorbance, window_start, window_end, automatic, min_points)
    data.frame(
      Measurement = meas[i], SampleID = ids[i], Initial_Abs = d$Absorbance[1],
      Slope = f$Slope, R2 = f$R2, N = f$N, Start_min = f$Start_min, End_min = f$End_min,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  out$R2_OK <- kinetic_r2_ok(out$R2, out$SampleID, out$Slope, r2_threshold)
  out[, c("Measurement", "SampleID", "Initial_Abs", "Slope", "R2", "R2_OK", "N", "Start_min", "End_min")]
}


# TRUE for the measurements whose absorbance at the start of the kinetic
# is outside the range of the protocol (Blank included).
cat_initial_abs_outside <- function(initial_abs, range = CAT_INITIAL_ABS_RANGE) {
  !is.na(initial_abs) & (initial_abs < range[1] - 1e-9 | initial_abs > range[2] + 1e-9)
}


## Blank correction --------------------------------------------------------

cat_blank_correction <- function(regression) {
  blank <- regression$Slope[regression$SampleID == "Blank"]
  mean_blank <- mean(blank, na.rm = TRUE)
  if (length(blank) == 0 || is.na(mean_blank)) {
    stop("At least one Blank measurement with a valid slope is required for the blank correction.", call. = FALSE)
  }
  regression$Mean_Blank_Slope <- mean_blank
  regression$Corrected_Slope <- ifelse(regression$SampleID == "Blank", NA_real_, regression$Slope - mean_blank)
  regression
}


## Catalase activity -------------------------------------------------------
# Units (epsilon in M-1 cm-1, slopes in a.u./min):
#   Delta[H2O2]/Delta t (M/min)  = - corrected slope / (epsilon x l)
#                                  (H2O2 decomposed: the absorbance decreases)
#   activity in the cuvette (U)  = Delta[H2O2]/Delta t x V total (L) x 10^6
#                                  (1 U = 1 µmol of H2O2 decomposed per min)
#   activity (U/mL)              = activity in the cuvette / V sample (mL)
#                                  x dilution factor of the extract
#   specific activity (U/mg)     = activity (U/mL) / [proteins] (mg/mL)
#                                = activity in the cuvette / (C prot x V sample)

cat_calculate_activity <- function(blank_data, measurement_table,
                                   total_volume_uL = CAT_DEFAULTS$total_volume,
                                   epsilon = CAT_DEFAULTS$epsilon,
                                   optical_path = CAT_DEFAULTS$path,
                                   r2_threshold = DEFAULT_R2_THRESHOLD) {
  params <- c(total_volume_uL, epsilon, optical_path)
  if (length(params) != 3 || anyNA(params) || any(params <= 0)) {
    stop("The total volume, the molar extinction coefficient and the optical path must all be greater than zero.", call. = FALSE)
  }
  smp <- blank_data[blank_data$SampleID != "Blank", , drop = FALSE]
  if (nrow(smp) == 0) stop("No sample measurement is available.", call. = FALSE)
  chk <- cat_validate_measurement_table(measurement_table, blank_data$Measurement, total_volume_uL)
  i <- match(smp$Measurement, chk$Measurement)
  vol <- chk[["Sample volume (\u00b5L)"]][i]
  dil <- chk$`Dilution factor used`[i]
  dh2o2 <- -smp$Corrected_Slope / (epsilon * optical_path)
  u_cuvette <- dh2o2 * total_volume_uL * 1e-6 * 1e6
  diluted <- u_cuvette / (vol / 1000)
  out <- data.frame(
    Measurement = smp$Measurement,
    SampleID = smp$SampleID,
    Slope = smp$Slope,
    R2 = smp$R2,
    R2_OK = smp$R2_OK,
    N = smp$N,
    Corrected_Slope = smp$Corrected_Slope,
    H2O2_rate = dh2o2 * 1000,
    `CAT activity in the cuvette (U)` = u_cuvette,
    Sample_volume = vol,
    `Activity - diluted extract (U/mL)` = diluted,
    `Dilution factor` = dil,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out[[CAT_ACTIVITY_COL]] <- diluted * dil
  names(out)[names(out) == "H2O2_rate"] <- CAT_RATE_COL
  names(out)[names(out) == "Sample_volume"] <- "Sample volume (\u00b5L)"
  rownames(out) <- NULL
  out
}

# Mean activity of each sample (technical replicates = measurements with
# the same SampleID).
cat_create_mean_results <- function(replicates) {
  x <- replicates[[CAT_ACTIVITY_COL]]
  vol <- replicates[["Sample volume (\u00b5L)"]]
  dil <- replicates[["Dilution factor"]]
  # Technical replicates = measurements of the same SampleID with the same
  # volume of extract and the same dilution factor. Measurements of a
  # sample with different volumes or dilutions are not replicates: they
  # are not averaged (one row per volume and dilution).
  key <- paste(replicates$SampleID, vol, dil, sep = "\r")
  keys <- unique(key)
  res <- lapply(keys, function(k) {
    i <- which(key == k)
    v <- x[i]
    v <- v[!is.na(v)]
    data.frame(
      SampleID = replicates$SampleID[i[1]],
      Sample_volume = vol[i[1]],
      Dilution = dil[i[1]],
      N_measurements = length(v),
      m = if (length(v) > 0) mean(v) else NA_real_,
      s = if (length(v) > 1) stats::sd(v) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  res <- do.call(rbind, res)
  names(res)[2:3] <- c("Sample volume (\u00b5L)", "Dilution factor")
  names(res)[5:6] <- paste(c("Mean", "SD"), CAT_ACTIVITY_COL)
  rownames(res) <- NULL
  res
}

# SampleIDs measured with several volumes of extract or dilution factors
# (several rows in the mean results).
cat_several_volumes <- function(mean_results) {
  n <- table(mean_results$SampleID)
  names(n)[n > 1]
}

cat_calculate_specific_activity <- function(mean_results, protein_source) {
  attached <- attach_proteins(mean_results, protein_source)
  attached$data[[CAT_SPECIFIC_COL]] <-
    attached$data[[paste("Mean", CAT_ACTIVITY_COL)]] / attached$data[[PROTEIN_VALUE_COLUMN]]
  attached
}


## Plot of a kinetic -------------------------------------------------------

# Kinetic of one measurement (see plot_kinetic()).
cat_plot_kinetic <- function(data_long, regression, measurement) {
  d <- data_long[data_long$Measurement == measurement, , drop = FALSE]
  r <- if (is.null(regression)) NULL else regression[regression$Measurement == measurement, , drop = FALSE]
  has_reg <- !is.null(r) && nrow(r) == 1 && !is.na(r$Start_min)
  used <- if (has_reg) d$Time_min >= r$Start_min - 1e-9 & d$Time_min <= r$End_min + 1e-9 else rep(FALSE, nrow(d))
  plot_kinetic(
    d$Time_min, d$Absorbance, used,
    main = paste0(measurement, if (has_reg && !identical(r$SampleID, measurement)) paste0(" (SampleID: ", r$SampleID, ")")),
    slope = if (has_reg) r$Slope else NA_real_,
    r2 = if (has_reg) r$R2 else NA_real_,
    ylab = "Absorbance at 240 nm"
  )
}
