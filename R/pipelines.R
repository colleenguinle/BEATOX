# Analysis functions for R scripts (used by the R code module) =============
# Each function runs the complete calculation of one module of the
# application, with the same functions and in the same order as the
# application, from the plate reader files to the final results. The
# "R code" module of the application generates a script that calls
# these functions with the settings used in the application, so that
# every analysis can be reproduced outside the application.


#' Plate layout of a 96-well plate
#'
#' Builds a plate layout (one row per plate row A-H, one column per
#' plate column 01-12) from the content of the eight rows of the plate.
#' Empty wells are written `""` or `NA`.
#'
#' @param A,B,C,D,E,F,G,H Character vectors of length 12: content (SampleID,
#'   `"Blank"`, `"Std..."`) of the wells of each row, from column 1 to 12.
#'
#' @return A data frame in the format of the plate layout tables of the
#'   application.
#' @examples
#' layout <- beatox_plate(A = c("Blank", "Blank", "Blank", rep("", 9)))
#' @export
beatox_plate <- function(A = NULL, B = NULL, C = NULL, D = NULL,
                        E = NULL, F = NULL, G = NULL, H = NULL) {
  rows <- list(A = A, B = B, C = C, D = D, E = E, F = F, G = G, H = H)
  plate <- create_plate()
  for (r in names(rows)) {
    v <- rows[[r]]
    if (is.null(v)) next
    v <- as.character(v)
    v[is.na(v)] <- ""
    if (length(v) > 12) stop("Row ", r, " has more than 12 wells.", call. = FALSE)
    v <- c(v, rep("", 12 - length(v)))
    plate[plate$Row == r, PLATE_COLUMNS] <- as.list(v)
  }
  plate
}


# R code of a plate layout (used by the R code module).
plate_to_code <- function(plate, indent = "  ") {
  q <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    paste0("c(", paste(encodeString(x, quote = "\""), collapse = ", "), ")")
  }
  rows <- vapply(PLATE_ROWS, function(r) {
    v <- unlist(plate[plate$Row == r, PLATE_COLUMNS], use.names = FALSE)
    if (all(is.na(v) | v == "")) NA_character_ else paste0(indent, "  ", r, " = ", q(v))
  }, character(1))
  rows <- rows[!is.na(rows)]
  paste0("beatox_plate(\n", paste(rows, collapse = ",\n"), "\n", indent, ")")
}


## Internal helpers --------------------------------------------------------

# Validation of the sample plates (shared with the application):
# each layout is validated, and a SampleID cannot be on two plates.
validate_samples_layouts <- function(longs, validate_one) {
  nn <- length(longs)
  res <- lapply(seq_len(nn), function(k) {
    tryCatch(
      validate_one(longs[[k]]),
      error = function(e) stop(
        if (nn > 1) paste0("Plate ", k, ": ") else "",
        conditionMessage(e), call. = FALSE
      )
    )
  })
  if (nn > 1) {
    ids <- lapply(longs, function(l) {
      unique(l$SampleID[!is.na(l$SampleID) & !grepl("^Blank[12]?$|^Std", l$SampleID)])
    })
    shared <- unique(unlist(lapply(seq_len(nn - 1), function(a) {
      unlist(lapply((a + 1):nn, function(b) intersect(ids[[a]], ids[[b]])))
    })))
    if (length(shared) > 0) {
      stop(
        "The technical replicates of a sample must all be on the same plate. ",
        "SampleID(s) found on several plates: ", paste(shared, collapse = ", "), ".",
        call. = FALSE
      )
    }
  }
  res
}

# Samples plates outside the application (same interface as the
# object returned by samples_plates_server()).
pipeline_plates <- function(layouts, validate_one) {
  if (is.data.frame(layouts)) layouts <- list(layouts)
  if (length(layouts) < 1 || length(layouts) > MAX_SAMPLES_PLATES) {
    stop("Give between 1 and ", MAX_SAMPLES_PLATES, " plate layouts.", call. = FALSE)
  }
  longs <- lapply(layouts, plate_to_long)
  validate_samples_layouts(longs, validate_one)
  nn <- length(layouts)
  list(
    n = function() nn,
    long_k = function(k) longs[[k]],
    long = function() bind_rows(lapply(seq_len(nn), function(k) {
      l <- longs[[k]]
      l$Well <- plate_well(k, l$Well, nn)
      l
    }))
  )
}

pipeline_files <- function(files, n, what) {
  files <- as.list(files)
  if (length(files) != n) {
    stop("Give one ", what, " per plate (", n, " plate", if (n > 1) "s", ").", call. = FALSE)
  }
  missing <- !file.exists(unlist(files))
  if (any(missing)) stop("File(s) not found: ", paste(unlist(files)[missing], collapse = ", "), call. = FALSE)
  files
}

# Sample table given as a data frame (SampleID, Dilution_factor
# [, Sample_volume_uL]).
pipeline_sample_table <- function(sample_table, with_volume) {
  if (!is.data.frame(sample_table) || !all(c("SampleID", "Dilution_factor") %in% names(sample_table))) {
    stop("'sample_table' must be a data frame with the columns SampleID and Dilution_factor",
         if (with_volume) " and Sample_volume_uL" else "", ".", call. = FALSE)
  }
  out <- data.frame(
    SampleID = as.character(sample_table$SampleID),
    Dilution_factor = as.character(sample_table$Dilution_factor),
    stringsAsFactors = FALSE
  )
  if (with_volume) {
    if (!"Sample_volume_uL" %in% names(sample_table)) {
      stop("'sample_table' must have a column Sample_volume_uL.", call. = FALSE)
    }
    out$Sample_volume_uL <- to_numeric(sample_table$Sample_volume_uL)
  }
  out
}

# Protein concentrations used for normalization: result of
# beatox_proteins(), a data frame (SampleID + protein concentration in
# mg/mL) or the path of a protein file.
pipeline_protein_source <- function(proteins) {
  if (is.null(proteins)) return(NULL)
  if (inherits(proteins, "beatox_proteins")) {
    return(list(ok = TRUE, data = proteins$proteins, label = "beatox_proteins() result", notes = character(0)))
  }
  if (is.character(proteins) && length(proteins) == 1) {
    fr <- read_protein_file(proteins, basename(proteins))
    return(list(ok = TRUE, data = fr$data, label = paste0("Protein file '", basename(proteins), "'"), notes = fr$notes))
  }
  if (is.data.frame(proteins)) {
    parsed <- protein_parse_table(proteins, "data frame")
    if (is.null(parsed)) stop("No SampleID and protein concentration columns found in 'proteins'.", call. = FALSE)
    return(list(ok = TRUE, data = parsed$data, label = "data frame", notes = parsed$notes))
  }
  stop("'proteins' must be the result of beatox_proteins(), a data frame or the path of a protein file.", call. = FALSE)
}

drop_wells <- function(df, wells) {
  if (length(wells) == 0) return(df)
  unknown <- setdiff(wells, df$Well)
  if (length(unknown) > 0) warning("Well(s) to remove not found: ", paste(unknown, collapse = ", "), call. = FALSE)
  df[!df$Well %in% wells, , drop = FALSE]
}

new_result <- function(x, class) structure(x, class = c(class, "beatox_result", "list"))

#' @export
print.beatox_result <- function(x, ...) {
  cat("<BEATOX result>", paste(setdiff(class(x), c("beatox_result", "list")), collapse = ", "), "\n")
  cat("Tables:", paste(names(x)[vapply(x, is.data.frame, logical(1))], collapse = ", "), "\n")
  invisible(x)
}


## Proteins (Bradford) -----------------------------------------------------

#' Protein concentrations (Bradford assay)
#'
#' Runs the complete calculation of the Proteins module: import of the
#' end-point readings, BSA calibration curve(s), protein concentrations of
#' the technical replicates (each plate corrected with its own Blank
#' wells) and means per sample.
#'
#' Every plate may hold blanks, standards and samples: standards and
#' samples on the same plate, a plate of standards and one or several
#' plates of samples, or several plates of standards (analyses on several
#' days). Each plate with standards gives a calibration curve (its blanks
#' and standards); the samples of a plate are calculated with the curve of
#' their own plate, or, for a plate without standards, with the only curve
#' or the curve given in `curve_for`.
#'
#' @param files Paths of the plate reader exports (one per plate).
#' @param layouts List of plate layouts (see [beatox_plate()]), one per plate.
#' @param sample_table Data frame with the columns `SampleID` and
#'   `Dilution_factor`.
#' @param curve_for With several plates of standards: number of the plate
#'   whose calibration curve is used for each plate (vector with one value
#'   per plate; the values of the plates with standards are ignored).
#'   `NULL` when there is a single plate of standards.
#' @param include_blank Include the Blank wells as the 0 mg/mL point (not
#'   recommended: the Bradford standard curve is not linear below the
#'   lowest standard).
#' @param removed_calibration_wells Calibration wells removed from the
#'   curve(s) (named "P<plate>-<well>" when there are several plates).
#' @param removed_wells Technical replicates (wells) removed before the means.
#' @param include_outside Include the wells outside the calibration range
#'   in the means.
#'
#' @return An object of class `beatox_proteins` with the tables
#'   `calibration_parameters`, `calibration_wells`, `replicates`, `means`
#'   and `proteins` (format used for the normalization of the other
#'   modules), and the fitted curve(s) (`calibration`: list named by the
#'   plate of each curve).
#' @export
beatox_proteins <- function(files, layouts, sample_table, curve_for = NULL,
                            include_blank = FALSE,
                            removed_calibration_wells = character(0),
                            removed_wells = character(0), include_outside = FALSE) {
  sp <- pipeline_plates(layouts, function(l) prot_validate_plate(l, "plate"))
  files <- pipeline_files(files, sp$n(), "data file")
  imp <- import_samples_plates(sp, files, function(f, l) prot_import_endpoint(file = f, plate_long = l), label = "Data file")

  std_plates <- prot_standard_plates(imp$data_long)
  assignment <- curve_assignment(sp$n(), std_plates, curve_for)
  points <- prot_all_calibration_points(imp$data_long)
  unknown <- setdiff(removed_calibration_wells, unlist(lapply(points, `[[`, "Well")))
  if (length(unknown) > 0) {
    warning("Calibration well(s) to remove not found: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  points <- lapply(points, function(d) d[!d$Well %in% removed_calibration_wells, , drop = FALSE])
  fits <- lapply(names(points), function(p) {
    tryCatch(
      prot_fit_calibration(points[[p]], include_blank = isTRUE(include_blank)),
      error = function(e) stop(curve_title("Calibration curve", p, length(points)), ": ", conditionMessage(e), call. = FALSE)
    )
  })
  names(fits) <- names(points)

  res <- prot_calculate_protein_concentration(
    prot_sample_rows(imp$data_long), fits, pipeline_sample_table(sample_table, FALSE),
    curve_for = assignment
  )
  reps <- drop_wells(res$replicates, removed_wells)

  new_result(list(
    calibration = fits,
    calibration_parameters = prot_cal_params_table(fits, assignment),
    calibration_wells = prot_cal_points_table(fits),
    replicates = reps,
    means = prot_create_mean_results(reps, isTRUE(include_outside)),
    proteins = prot_means_for_normalisation(reps, isTRUE(include_outside)),
    info = res$info
  ), "beatox_proteins")
}


## Catalase activity (spectrophotometer cuvettes) --------------------------

#' Catalase activity (spectrophotometer cuvettes)
#'
#' Runs the complete calculation of the Catalase activity module: import
#' of the kinetics (one file per measurement, or one file with all the
#' measurements), linear regression of the initial part of each kinetic,
#' blank correction, rate of H2O2 decomposition, activity of each
#' measurement and of each sample (mean of the technical replicates) and,
#' when protein concentrations are given, specific activity.
#'
#' @param files Paths of the kinetic files, one file per measurement (the
#'   name of the file without its extension is the name of the
#'   measurement). Use `files` or `combined_file`.
#' @param combined_file Path of a single file with all the kinetics: a
#'   time column ("Time/s") and one absorbance column per measurement, the
#'   names of the measurements being in the row above the header.
#' @param sheet Sheet of `combined_file` (Excel file; default: the first).
#' @param measurement_table Data frame with the columns `Measurement`,
#'   `SampleID` (`"Blank"` for the blank), `Sample_volume_uL` and
#'   `Dilution_factor`. `NULL` (default): table built from the names of the
#'   measurements (volume of extract written in the name, e.g.,
#'   `"C4 1-13 10UL"`, otherwise `sample_volume`).
#' @param sample_volume Volume of extract in the cuvette (µL), used when
#'   `measurement_table` is `NULL`.
#' @param total_volume Final volume in the cuvette (µL).
#' @param window_start,window_end Regression window (min).
#' @param automatic Select automatically the most linear part of the
#'   window (as for the AChE and GST modules).
#' @param min_points Minimum number of points of a regression.
#' @param r2_threshold R² threshold used to flag the regressions.
#' @param removed_measurements Measurements removed after the regression.
#' @param epsilon Molar extinction coefficient of H2O2 at 240 nm
#'   (M-1 cm-1).
#' @param optical_path Optical path of the cuvette (cm).
#' @param removed_replicates Measurements removed before the means.
#' @param proteins Protein concentrations for the specific activity (see
#'   [beatox_ache()]; `NULL`: no specific activity).
#'
#' @return An object of class `beatox_catalase` with the tables
#'   `measurement_table`, `regression`, `blank_correction`, `replicates`,
#'   `means` and `specific` (or `NULL`), and the imported kinetics (`data`).
#' @examples
#' res <- beatox_catalase(
#'   combined_file = beatox_example_file("Catalase_kinetics_all_samples.xlsx"),
#'   automatic = TRUE
#' )
#' head(res$means)
#' @export
beatox_catalase <- function(files = NULL, combined_file = NULL, sheet = NULL,
                            measurement_table = NULL,
                            sample_volume = CAT_DEFAULTS$sample_volume,
                            total_volume = CAT_DEFAULTS$total_volume,
                            window_start = CAT_DEFAULTS$window_start,
                            window_end = CAT_DEFAULTS$window_end, automatic = FALSE,
                            min_points = CAT_DEFAULTS$min_points,
                            r2_threshold = DEFAULT_R2_THRESHOLD,
                            removed_measurements = character(0),
                            epsilon = CAT_DEFAULTS$epsilon,
                            optical_path = CAT_DEFAULTS$path,
                            removed_replicates = character(0),
                            proteins = NULL) {
  if (is.null(files) == is.null(combined_file)) {
    stop("Give either 'files' (one file per measurement) or 'combined_file'.", call. = FALSE)
  }
  imp <- if (!is.null(files)) cat_import_files(files) else cat_import_combined(combined_file, sheet = sheet)
  tab <- if (is.null(measurement_table)) {
    cat_default_measurement_table(imp$measurements, sample_volume)
  } else {
    as.data.frame(measurement_table, stringsAsFactors = FALSE)
  }
  cat_validate_measurement_table(tab, imp$measurements, total_volume)
  drop_meas <- function(df, m) {
    unknown <- setdiff(m, df$Measurement)
    if (length(unknown) > 0) warning("Measurement(s) to remove not found: ", paste(unknown, collapse = ", "), call. = FALSE)
    df[!df$Measurement %in% m, , drop = FALSE]
  }
  reg <- cat_calculate_regression(imp$data_long, tab, window_start = window_start,
                                  window_end = window_end, automatic = automatic,
                                  min_points = min_points, r2_threshold = r2_threshold)
  reg <- drop_meas(reg, removed_measurements)
  bd <- cat_blank_correction(reg)
  reps <- drop_meas(
    cat_calculate_activity(bd, tab, total_volume_uL = total_volume, epsilon = epsilon, optical_path = optical_path),
    removed_replicates
  )
  means <- cat_create_mean_results(reps)
  source <- pipeline_protein_source(proteins)
  new_result(list(
    data = imp$data_long,
    measurement_table = cat_check_measurement_table(tab, total_volume),
    regression = reg,
    blank_correction = bd,
    replicates = reps,
    means = means,
    specific = if (is.null(source)) NULL else cat_calculate_specific_activity(means, source)$data
  ), "beatox_catalase")
}


## AChE and GST activities (enzyme kinetics) -------------------------------

# AChE and GST activities: same calculation, different parameters
# (ACHE_ASSAY, GST_ASSAY). Called by beatox_ache() and beatox_gst(),
# which give the default value of every parameter.
enzyme_pipeline <- function(assay = c("AChE", "GST"), files, layouts, sample_table,
                         r2_threshold = DEFAULT_R2_THRESHOLD,
                         min_points = MIN_REGRESSION_POINTS,
                         window_start, window_end,
                         automatic = FALSE,
                         removed_regression_wells = character(0),
                         epsilon, total_volume, optical_path,
                         removed_wells = character(0), proteins = NULL) {
  assay <- match.arg(assay)
  sp <- pipeline_plates(layouts, enz_validate_plate)
  files <- pipeline_files(files, sp$n(), "data file")
  imp <- import_samples_plates(
    sp, files,
    function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
    label = "Data file"
  )
  reg <- enz_calculate_regression(imp$data_long, r2_threshold = r2_threshold, min_points = as.integer(min_points),
                                  window_start = window_start, window_end = window_end, automatic = automatic)
  reg <- drop_wells(reg, removed_regression_wells)
  bd <- enz_calculate_blank_correction(reg)
  act <- enz_calculate_enzyme_activity(
    blank_data = bd, total_volume_uL = total_volume,
    extinction_coefficient_mM_inv_cm_inv = epsilon, optical_path_cm = optical_path,
    sample_table = pipeline_sample_table(sample_table, TRUE), assay_name = assay
  )
  reps <- drop_wells(enz_create_replicate_results(act, assay, r2_threshold), removed_wells)
  means <- enz_create_mean_results(reps, assay)
  source <- pipeline_protein_source(proteins)
  new_result(list(
    regression = reg,
    blank_correction = bd,
    replicates = reps,
    means = means,
    specific = if (is.null(source)) NULL else enz_calculate_specific_activity(means, source, assay)$data
  ), c(paste0("beatox_", tolower(assay)), "beatox_enzyme"))
}


# beatox_ache() and beatox_gst() are in fct_ache.R and fct_gst.R.


## SOD activity ------------------------------------------------------------

#' SOD activity
#'
#' Runs the complete calculation of the SOD activity module: import of the
#' kinetic readings, slopes over a common regression window, blank
#' corrections (Blank1, Blank2), calibration curve(s) log10(SOD) vs %
#' inhibition, SOD activities of the technical replicates, means per sample,
#' dilution linearity check and, when protein concentrations are given,
#' specific activity.
#'
#' Every plate may hold blanks, standards and samples, in any combination
#' (see [beatox_proteins()]): each plate with standards gives a calibration
#' curve; a plate without standards uses the only curve, or the curve given
#' in `curve_for`. Every plate needs its own Blank1 and Blank2 wells.
#'
#' @param files Paths of the kinetic exports (one per plate).
#' @param layouts List of plate layouts (see [beatox_plate()]), one per plate.
#' @param sample_table Data frame with `SampleID`, `Dilution_factor` and
#'   `Sample_volume_uL`.
#' @param curve_for With several plates of standards: number of the plate
#'   whose calibration curve is used for each plate (one value per plate).
#' @param window_start,window_end Regression window (min).
#' @param removed_calibration_wells Calibration wells (blanks and standards
#'   of the plates with standards) removed.
#' @param inhibition_min,inhibition_max Working range of the % inhibition.
#' @param removed_regression_wells Sample and blank wells removed after the
#'   regression.
#' @param standard_volume Volume of standard solution in the wells (µL).
#' @param removed_wells Technical replicates removed before the means.
#' @param include_outside Include the wells outside the calibration range
#'   in the means.
#' @param proteins Protein concentrations (see [beatox_ache()]).
#'
#' @return An object of class `beatox_sod` with the tables
#'   `calibration_parameters`, `calibration_wells`, `regression`,
#'   `replicates`, `means`, `dilution_check` and `specific`, and the
#'   calibration curve(s) (`calibration`: list named by plate).
#' @export
beatox_sod <- function(files, layouts, sample_table, curve_for = NULL,
                       window_start = SOD_DEFAULT_WINDOW_START,
                       window_end = SOD_DEFAULT_WINDOW_END,
                       removed_calibration_wells = character(0),
                       inhibition_min = SOD_DEFAULT_INHIBITION_MIN,
                       inhibition_max = SOD_DEFAULT_INHIBITION_MAX,
                       removed_regression_wells = character(0),
                       standard_volume = SOD_DEFAULT_STANDARD_VOLUME,
                       removed_wells = character(0), include_outside = FALSE,
                       proteins = NULL) {
  sp <- pipeline_plates(layouts, function(l) sod_validate_plate(l, "plate"))
  files <- pipeline_files(files, sp$n(), "data file")
  imp <- import_samples_plates(
    sp, files,
    function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
    label = "Data file"
  )
  std_plates <- sod_standard_plates(imp$data_long)
  assignment <- curve_assignment(sp$n(), std_plates, curve_for)

  cal_long <- sod_calibration_rows(imp$data_long)
  cal_reg <- drop_wells(
    sod_calculate_regression(cal_long, sod_select_window(cal_long$Time_min, window_start, window_end)),
    removed_calibration_wells
  )
  fits <- sod_fit_by_plate(cal_reg, inhibition_min = inhibition_min, inhibition_max = inhibition_max)

  smp_long <- sod_sample_rows(imp$data_long)
  smp_reg <- drop_wells(
    sod_calculate_regression(smp_long, sod_select_window(smp_long$Time_min, window_start, window_end)),
    removed_regression_wells
  )
  res <- sod_calculate_activity(
    regression_data = smp_reg, fit = fits,
    dilution_table = pipeline_sample_table(sample_table, TRUE),
    standard_volume_uL = standard_volume,
    curve_for = assignment
  )
  reps <- drop_wells(res$replicates, removed_wells)
  means <- sod_create_mean_results(reps, include_outside = isTRUE(include_outside))
  source <- pipeline_protein_source(proteins)
  specific <- NULL
  if (!is.null(source)) {
    attached <- attach_proteins(
      means |> select(SampleID, N_used, `Mean SOD activity (U/mL)`, `SD SOD activity (U/mL)`),
      source
    )
    specific <- attached$data |>
      mutate(`SOD specific activity (U/mg proteins)` = `Mean SOD activity (U/mL)` / `Protein concentration (mg/mL)`)
  }
  new_result(list(
    calibration = fits,
    calibration_parameters = sod_cal_params_table(fits, assignment),
    calibration_wells = sod_cal_points_table(fits),
    regression = smp_reg,
    replicates = reps,
    means = means,
    dilution_check = sod_dilution_check(means),
    specific = specific
  ), "beatox_sod")
}


## LOOH (FOX assay) --------------------------------------------------------

#' LOOH concentrations (FOX assay)
#'
#' Runs the complete calculation of the LOOH module: import of the
#' readings before and after Fe(II), TBH calibration curve(s), TBH
#' equivalents of the technical replicates, means per sample and, when
#' protein concentrations are given, LOOH per mg of proteins.
#'
#' Every plate may hold blanks, standards and samples, in any combination
#' (see [beatox_proteins()]): each plate with standards gives a calibration
#' curve; a plate without standards uses the only curve, or the curve given
#' in `curve_for`.
#'
#' @param files_before,files_after Paths of the exports of each plate read
#'   before and after the addition of Fe(II) (one per plate, same order).
#' @param layouts List of plate layouts (see [beatox_plate()]), one per plate.
#' @param sample_table Data frame with `SampleID`, `Dilution_factor` and
#'   `Sample_volume_uL`.
#' @param curve_for With several plates of standards: number of the plate
#'   whose calibration curve is used for each plate (one value per plate).
#' @param standard_volume Volume of standard in the wells (µL).
#' @param include_blank Include the Blank wells as the 0 µM point.
#' @param removed_calibration_wells Calibration wells removed from the
#'   curve(s).
#' @param removed_wells Technical replicates removed before the means.
#' @param include_outside Include the wells outside the calibration range
#'   in the means.
#' @param proteins Protein concentrations (see [beatox_ache()]).
#'
#' @return An object of class `beatox_looh` with the tables
#'   `calibration_parameters`, `calibration_wells`, `replicates`, `means`
#'   and `final` (or `NULL`), and the calibration curve(s) (`calibration`:
#'   list named by plate).
#' @export
beatox_looh <- function(files_before, files_after, layouts, sample_table, curve_for = NULL,
                        standard_volume = LOOH_DEFAULT_LOADING_VOLUME, include_blank = TRUE,
                        removed_calibration_wells = character(0),
                        removed_wells = character(0), include_outside = FALSE,
                        proteins = NULL) {
  sp <- pipeline_plates(layouts, function(l) looh_validate_plate(l, "plate"))
  nn <- sp$n()
  files_before <- pipeline_files(files_before, nn, "data file (before Fe(II))")
  files_after <- pipeline_files(files_after, nn, "data file (after Fe(II))")
  imp <- looh_import_plates(files_before, files_after, sp)

  std_plates <- looh_standard_plates(imp$all_long)
  assignment <- curve_assignment(nn, std_plates, curve_for)
  points <- looh_all_calibration_points(imp$cal_long)
  unknown <- setdiff(removed_calibration_wells, unlist(lapply(points, `[[`, "Well")))
  if (length(unknown) > 0) {
    warning("Calibration well(s) to remove not found: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  points <- lapply(points, function(d) d[!d$Well %in% removed_calibration_wells, , drop = FALSE])
  fits <- lapply(names(points), function(p) {
    tryCatch(
      looh_fit_calibration(points[[p]], include_blank = isTRUE(include_blank)),
      error = function(e) stop(curve_title("Calibration curve", p, length(points)), ": ", conditionMessage(e), call. = FALSE)
    )
  })
  names(fits) <- names(points)

  res <- looh_calculate_tbh(
    sample_long = imp$smp_long, fit = fits,
    sample_table = pipeline_sample_table(sample_table, TRUE),
    standard_volume = standard_volume,
    curve_for = assignment
  )
  reps <- drop_wells(res$replicates, removed_wells)
  means <- looh_create_mean_results(reps, isTRUE(include_outside))
  source <- pipeline_protein_source(proteins)
  new_result(list(
    calibration = fits,
    calibration_parameters = looh_cal_params_table(fits, assignment),
    calibration_wells = looh_cal_points_table(fits),
    replicates = reps,
    means = means,
    final = if (is.null(source)) NULL else looh_normalise_to_proteins(means, source)$data
  ), "beatox_looh")
}


## Statistical models and IBR-T ------------------------------------------

#' Statistical comparison of experimental conditions
#'
#' Runs the analysis of the Statistical models module for every
#' variable of a data table (one row per individual, columns
#' `Sample`, `Group` (or `Groupe`, `Condition` or `Site`), optional
#' `Tank`, one column per biological response).
#'
#' @param data_file Path of the data table (.csv, .txt, .xlsx, .xls).
#' @param reference Reference condition (default: first condition of the
#'   table).
#' @param families Named character vector: distribution of each biological
#'   response (`"gamma"` or `"gaussian"`); responses not listed use the
#'   default (`"gamma"`).
#' @param comparisons `"reference"` (each condition vs the reference, Holm)
#'   or `"all"` (all pairs, Tukey).
#' @param alpha Significance threshold.
#' @param robustness Run the permutation test (robustness check).
#' @param ignore_tank Ignore the tank effect.
#' @param variance_model `"common"` or `"condition"` (one dispersion per
#'   condition).
#' @param exclusions Data frame of the values removed, with the columns
#'   `Sample` and `Variable` (and optionally `Row_ID`, the row of the
#'   individual in the table, used when Sample names are duplicated).
#' @param fdr Add the Benjamini-Hochberg correction across responses to the
#'   summary table.
#'
#' @return An object of class `beatox_stats` with `data` (imported table),
#'   `results` (one analysis per variable, see
#'   [ibrt_calculate()]), `summary` and the parameters.
#' @export
beatox_stats <- function(data_file, reference = NULL, families = NULL,
                        comparisons = c("reference", "all"), alpha = STATS_DEFAULT_ALPHA,
                        robustness = FALSE, ignore_tank = FALSE,
                        variance_model = c("common", "condition"),
                        exclusions = NULL, fdr = FALSE) {
  comparisons <- match.arg(comparisons)
  variance_model <- match.arg(variance_model)
  imp <- stats_prepare_data(stats_read_table(data_file, basename(data_file)))
  data <- imp$data
  if (is.null(reference)) reference <- levels(data$Condition)[1]
  if (!reference %in% levels(data$Condition)) stop("Unknown reference condition: ", reference, call. = FALSE)

  if (!is.null(exclusions) && nrow(exclusions) > 0) {
    if (!"Row_ID" %in% names(exclusions)) {
      exclusions$Row_ID <- data$Row_ID[match(exclusions$Sample, data$Sample)]
    }
    exclusions <- exclusions[!is.na(exclusions$Row_ID), c("Row_ID", "Variable"), drop = FALSE]
  } else {
    exclusions <- stats_empty_exclusions()
  }
  clean <- stats_apply_exclusions(data, exclusions)

  fam <- stats::setNames(rep(STATS_DEFAULT_FAMILY, length(imp$variables)), imp$variables)
  if (!is.null(families)) fam[intersect(names(families), names(fam))] <- families[intersect(names(families), names(fam))]

  results <- stats::setNames(lapply(imp$variables, function(v) {
    stats_analyse_safely(
      data = clean, variable = v, family = fam[[v]], alpha = alpha,
      comparisons = comparisons, reference = reference, robustness = isTRUE(robustness),
      ignore_tank = isTRUE(ignore_tank), variance_model = variance_model,
      has_tank = isTRUE(imp$has_tank)
    )
  }), imp$variables)

  summary <- as.data.frame(bind_rows(lapply(names(results), function(v) stats_summary_row(results[[v]], v))),
                           check.names = FALSE)
  if (isTRUE(fdr)) {
    summary$`p value (BH-adjusted across variables)` <- stats::p.adjust(summary$`p value`, method = "BH")
  }
  if (!isTRUE(robustness)) summary$`p (permutation)` <- NULL

  new_result(list(
    data = clean,
    results = results,
    summary = summary,
    reference = reference,
    alpha = alpha,
    families = fam
  ), "beatox_stats")
}


#' IBR-T index from a statistical analysis
#'
#' Computes the IBR-T index (see [ibrt_calculate()]) from the result of
#' [beatox_stats()], with its reference condition and significance threshold.
#'
#' @param stats Result of [beatox_stats()].
#' @return See [ibrt_calculate()].
#' @export
beatox_ibrt <- function(stats) {
  if (!inherits(stats, "beatox_stats")) stop("'stats' must be the result of beatox_stats().", call. = FALSE)
  ibrt_calculate(stats$results, stats$reference, stats$alpha)
}


#' Univariate tests of groups
#'
#' Runs the analysis of the Univariate tests module for every variable of
#' a data table (one row per individual, columns `Sample`, `Group` (or
#' `Groupe`, `Condition` or `Site`), optional `Tank` (not used), one column
#' per variable):
#' Shapiro-Wilk test on the residuals of the one-way model, Levene test
#' (centered on the medians), potential outliers (Tukey's rule), global
#' test (Student / Welch t-test or Wilcoxon-Mann-Whitney test for 2 groups;
#' one-way ANOVA, Welch ANOVA or Kruskal-Wallis test otherwise), pairwise
#' comparisons (Tukey HSD, Dunnett, Games-Howell or Dunn test) and letters /
#' stars of the graphs.
#'
#' @param data_file Path of the data table (`.csv`, `.txt`, `.xlsx`, `.xls`).
#' @param alpha Significance threshold.
#' @param comparisons `"all"` (all pairs) or `"reference"` (each group
#'   vs the reference).
#' @param reference Reference group (first group by default).
#' @param p_adjust Correction of the p-values of the pairwise comparisons
#'   (`"holm"`, `"BH"` or `"bonferroni"`; the Tukey HSD test includes its
#'   own correction).
#' @param test `"auto"` (choice from the assumption tests), `"parametric"`
#'   or `"nonparametric"`.
#' @param protected Pairwise differences shown (letters, stars) only when
#'   the global test is significant.
#' @param letter_order Order of the letters: `"mean"` (groups ranked by
#'   decreasing mean, the highest group gets "a") or `"groups"` (the first
#'   group gets "a").
#' @param exclusions Data frame of the values removed from the analysis of
#'   one variable (the other variables of the individual are kept), with
#'   the columns `Sample` and `Variable` (and optionally `Row_ID`, the row
#'   of the individual in the table, used when Sample names are duplicated).
#' @return A list: `results` (one list per variable), `summary`,
#'   `descriptive`, `normality_residuals` (test used for the decision),
#'   `normality` (Shapiro-Wilk in each group, description only),
#'   `outliers`, `homogeneity`, `global`, `pairwise` and `annotations` (data
#'   frames gathering all variables).
#' @export
beatox_univariate <- function(data_file, alpha = UNI_DEFAULT_ALPHA,
                              comparisons = c("all", "reference"), reference = NULL,
                              p_adjust = c("holm", "BH", "bonferroni"),
                              test = c("auto", "parametric", "nonparametric"),
                              protected = TRUE, letter_order = c("mean", "groups"),
                              exclusions = NULL) {
  comparisons <- match.arg(comparisons)
  letter_order <- match.arg(letter_order)
  p_adjust <- match.arg(p_adjust)
  test <- match.arg(test)
  imp <- stats_prepare_data(stats_read_table(data_file, basename(data_file)))
  data <- imp$data
  if (!is.null(exclusions) && nrow(exclusions) > 0) {
    if (!"Row_ID" %in% names(exclusions)) {
      exclusions$Row_ID <- data$Row_ID[match(exclusions$Sample, data$Sample)]
    }
    exclusions <- exclusions[!is.na(exclusions$Row_ID), c("Row_ID", "Variable"), drop = FALSE]
    data <- stats_apply_exclusions(data, exclusions)
  }
  if (!is.null(reference) && !reference %in% levels(data$Condition)) {
    stop("Unknown reference condition: ", reference, call. = FALSE)
  }
  results <- stats::setNames(lapply(imp$variables, function(v) {
    uni_analyse_safely(
      data = data, variable = v, alpha = alpha, comparisons = comparisons,
      reference = reference, p_adjust = p_adjust, test = test, protected = protected,
      letter_order = letter_order
    )
  }), imp$variables)
  gather <- function(part) {
    rows <- lapply(results, function(res) {
      if (!is.null(res$error) || is.null(res[[part]]) || nrow(res[[part]]) == 0) return(NULL)
      cbind(`Variable` = res$label, res[[part]], stringsAsFactors = FALSE)
    })
    rows <- rows[!vapply(rows, is.null, logical(1))]
    if (length(rows) == 0) return(NULL)
    as.data.frame(dplyr::bind_rows(rows), check.names = FALSE)
  }
  annotations <- do.call(rbind, lapply(results, function(res) {
    if (!is.null(res$error)) return(NULL)
    ann <- res$annotation
    lab <- if (ann$type == "bracket") stats::setNames(c("", ann$label), ann$pair) else ann$labels
    data.frame(`Variable` = res$label, Condition = names(lab), Annotation = unname(lab),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  if (!is.null(annotations)) rownames(annotations) <- NULL
  summary <- do.call(rbind, lapply(names(results), function(v) uni_summary_row(results[[v]], v)))
  rownames(summary) <- NULL
  list(
    results = results,
    summary = summary,
    descriptive = gather("descriptive"),
    normality_residuals = gather("shapiro_resid"),
    normality = gather("shapiro"),
    outliers = gather("outliers"),
    homogeneity = gather("levene"),
    global = gather("global"),
    pairwise = gather("pairwise"),
    annotations = annotations
  )
}


#' Multivariate analyses of a data table
#'
#' Runs the analyses of the Multivariate analyses module on a data table
#' (one row per individual: `Sample`, `Group` (or `Groupe`, `Condition` or
#' `Site`), optional
#' `Tank`, and numeric variables): PCA, correlations, values of the
#' heatmap, PERMANOVA with PERMDISP, and the integrated index: IBR-T
#' (Catteau et al., 2023) when a reference group is given, original IBR
#' (Beliaeff and Burgeot, 2002) otherwise.
#'
#' @param data_file Path of the data table (`.csv`, `.txt`, `.xlsx`, `.xls`).
#' @param variables Variables analyzed (all the numeric columns by default).
#' @param positive_only Replace the negative or zero values by NA.
#' @param missing Missing values replaced by the `"median"` or the `"mean"`
#'   of the variable, or individuals with a missing value removed
#'   (`"complete"`); PCA, heatmap and PERMANOVA (z-scores of the variables).
#' @param log Log10 transformation of the variables before the z-scores
#'   (PCA, heatmap, PERMANOVA).
#' @param reference Reference group of the IBR-T index (`NULL`: original IBR).
#' @param source Significance of the differences with the reference:
#'   `"univariate"` (univariate tests) or `"models"` (statistical models).
#' @param alpha Significance threshold.
#' @param permutations Number of permutations of the PERMANOVA.
#' @param comparisons Pairwise PERMANOVA: `"all"` or `"reference"`.
#' @param cor_method `"spearman"` or `"pearson"`.
#' @param inhibited Original IBR: variables whose biological effect is an
#'   inhibition (e.g., `"AChE"`): their standardized values are reversed
#'   (Z = -Y; Beliaeff and Burgeot, 2002).
#' @return A list: `data`, `pca`, `correlations`, `heatmap` (group means
#'   of the z-scores), `permanova` and `index`.
#' @export
beatox_multivariate <- function(data_file, variables = NULL, positive_only = TRUE,
                                missing = c("median", "mean", "complete"), log = FALSE, reference = NULL, source = c("univariate", "models"), alpha = 0.05,
                                permutations = 999, comparisons = c("all", "reference"),
                                cor_method = c("spearman", "pearson"), inhibited = NULL) {
  missing <- match.arg(missing)
  source <- match.arg(source)
  comparisons <- match.arg(comparisons)
  cor_method <- match.arg(cor_method)
  imp <- stats_prepare_data(stats_read_table(data_file, basename(data_file)), positive_only = positive_only)
  if (is.null(variables)) variables <- imp$variables
  unknown <- setdiff(variables, imp$variables)
  if (length(unknown) > 0) stop("Unknown variable(s): ", paste(unknown, collapse = ", "), call. = FALSE)
  # z-scores (variables in different units); IBR-T / IBR on the raw values
  m <- multi_matrix(imp$data, variables, missing = missing, scale = "zscore", log = log)
  index <- if (is.null(reference)) {
    ibr_original(imp$data, variables, inhibited = if (is.null(inhibited)) character(0) else inhibited)
  } else {
    results <- if (source == "models") {
      ibrt_results_models(imp$data, variables, reference, alpha, has_tank = imp$has_tank)
    } else {
      ibrt_results_univariate(imp$data, variables, reference, alpha)
    }
    ibrt_calculate(results, reference, alpha)
  }
  list(
    data = imp,
    pca = multi_pca(m),
    correlations = multi_correlations(imp$data, variables, method = cor_method),
    heatmap = multi_heatmap_matrix(m, "means"),
    permanova = multi_permanova(m, permutations = permutations, comparisons = comparisons,
                                reference = reference, alpha = alpha),
    index = index
  )
}
