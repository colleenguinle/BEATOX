# LOOH concentration (Arab and Steghens, 2004) - calculation functions ==========
# All function names, reactive values and input/output ids
# specific to this module use the "looh_" prefix.
# Principle: lipid hydroperoxides (LOOH) oxidize Fe(II) into
# Fe(III) in acidic medium; Fe(III) forms a colored complex
# with xylenol orange, quantified at 620 nm. Each plate is read
# twice: before and after the addition of the Fe(II) solution.
# - Delta Abs = Abs after Fe(II) - Abs before Fe(II)
# - Calibration: tert-butyl hydroperoxide (TBH), standards
# named with their concentration IN THE TUBES (µM).
# - LOOH (µmol TBH/mg proteins) =
# [(DeltaAbs sample - DeltaAbs Blank - intercept) / slope]
# x (V standard / V sample) x dilution factor
# / ([proteins] (g/L) x 10^3)

LOOH_STD_PATTERN <- "^Std[0-9]+([.,][0-9]+)?$"
LOOH_DEFAULT_LOADING_VOLUME <- 5 # µL of standard / sample per well
LOOH_DEFAULT_R2_THRESHOLD <- 0.99


## Nomenclature helpers and plate layout validation ------------------------

looh_is_standard <- function(sample_id) {
  !is.na(sample_id) & str_detect(coalesce(sample_id, ""), LOOH_STD_PATTERN)
}

looh_is_sample <- function(sample_id) {
  !is.na(sample_id) & sample_id != "Blank" & !looh_is_standard(sample_id)
}

looh_parse_concentration <- function(sample_id) {
  conc <- rep(NA_real_, length(sample_id))
  is_blank <- !is.na(sample_id) & sample_id == "Blank"
  is_std <- looh_is_standard(sample_id)
  conc[is_blank] <- 0
  conc[is_std] <- to_numeric(str_remove(sample_id[is_std], "^Std"))
  conc
}

looh_sample_ids <- function(plate_long) {
  ids <- plate_long$SampleID
  unique(ids[looh_is_sample(ids)])
}


# plate_type: "plate" (plate of the application, which may hold blanks,
# standards and samples; see prot_validate_plate()), "calibration" or
# "samples".
looh_validate_plate <- function(
  plate_long,
  plate_type = c("plate", "calibration", "samples")
) {
  plate_type <- match.arg(plate_type)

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

  ids <- assigned$SampleID
  is_blank <- ids == "Blank"
  is_std <- looh_is_standard(ids)
  is_smp <- looh_is_sample(ids)

  notes <- character(0)

  if (plate_type == "plate") {
    if (!any(is_std) && !any(is_smp)) {
      stop("The plate contains only Blank wells: add standards (Std...) and/or samples.")
    }
    out <- list(
      type = plate_type,
      assigned_wells = nrow(assigned),
      blank_wells = sum(is_blank),
      standard_wells = sum(is_std),
      sample_wells = sum(is_smp),
      distinct_samples = length(unique(ids[is_smp])),
      notes = notes
    )
    if (any(is_std)) {
      cal_long <- plate_long
      cal_long$SampleID[looh_is_sample(cal_long$SampleID)] <- NA_character_
      cal <- tryCatch(
        looh_validate_plate(cal_long, "calibration"),
        error = function(e) stop("Calibration curve of this plate: ", conditionMessage(e), call. = FALSE)
      )
      out$distinct_standards <- cal$distinct_standards
      out$concentrations <- cal$concentrations
      out$notes <- c(out$notes, cal$notes)
    } else if (!any(is_blank)) {
      out$notes <- c(
        out$notes,
        paste0(
          "No Blank well on this plate: the mean Blank of the plate of its ",
          "calibration curve will be used."
        )
      )
    }
    return(out)
  }

  if (plate_type == "calibration") {
    if (!any(is_blank)) {
      stop("The plate of a calibration curve must contain at least one Blank well.")
    }

    if (any(is_smp)) {
      stop(
        "Unrecognized IDs on the calibration plate: ",
        paste(unique(ids[is_smp]), collapse = ", "),
        ". Use 'Blank' and 'Std<TBH concentration in the tube, \u00b5M>' ",
        "(e.g., Std1600, Std6.25)."
      )
    }

    standard_ids <- unique(ids[is_std])

    if (length(standard_ids) < 2) {
      stop(
        "The plate of a calibration curve must contain at least two distinct ",
        "standards (e.g., Std1600, Std800, ...)."
      )
    }

    standard_conc <- looh_parse_concentration(standard_ids)

    if (anyNA(standard_conc) || any(standard_conc <= 0) ||
      anyDuplicated(standard_conc)) {
      stop(
        "Standard names must correspond to distinct, strictly positive ",
        "TBH concentrations in the tubes (e.g., Std1600, Std800)."
      )
    }

    if (length(standard_ids) < 3) {
      notes <- c(
        notes,
        "Fewer than 3 standards: the calibration curve will be poorly constrained."
      )
    }

    return(
      list(
        type = plate_type,
        assigned_wells = nrow(assigned),
        blank_wells = sum(is_blank),
        standard_wells = sum(is_std),
        distinct_standards = length(standard_ids),
        concentrations = paste(sort(standard_conc), collapse = ", "),
        notes = notes
      )
    )
  }

  # Samples plate
  if (any(is_std)) {
    stop(
      "Standards (Std...) must be placed on the calibration plate, ",
      "not on the sample plate."
    )
  }

  if (!any(is_smp)) {
    stop("The sample plate must contain at least one sample well.")
  }

  if (!any(is_blank)) {
    notes <- paste0(
      "No Blank well on the sample plate: the mean Blank of the ",
      "calibration plate will be used."
    )
  }

  list(
    type = plate_type,
    assigned_wells = nrow(assigned),
    blank_wells = sum(is_blank),
    sample_wells = sum(is_smp),
    distinct_samples = length(unique(ids[is_smp])),
    notes = notes
  )
}


looh_print_plate_status <- function(validation) {
  if (is.null(validation)) {
    cat("Plate layout has not been validated yet.")
    return(invisible(NULL))
  }

  cat("Assigned wells:", validation$assigned_wells, "\n")
  cat("Blank wells:", validation$blank_wells, "\n")

  if (validation$type == "plate") {
    cat("Standard wells:", validation$standard_wells, "\n")
    if (validation$standard_wells > 0) {
      cat("TBH concentrations in the tubes (\u00b5M):", validation$concentrations, "\n")
    }
    cat("Sample wells:", validation$sample_wells, "\n")
    cat("Distinct samples:", validation$distinct_samples, "\n")
  } else if (validation$type == "calibration") {
    cat("Standard wells:", validation$standard_wells, "\n")
    cat("Distinct standards:", validation$distinct_standards, "\n")
    cat(
      "TBH concentrations in the tubes (\u00b5M):",
      validation$concentrations,
      "\n"
    )
  } else {
    cat("Sample wells:", validation$sample_wells, "\n")
    cat("Distinct samples:", validation$distinct_samples, "\n")
  }

  for (note in validation$notes) {
    cat("Note:", note, "\n")
  }

  invisible(NULL)
}


## Sample loading volumes and dilution factors -----------------------------
# Shared sample table (section 3b). The calibration curve is built
# with a fixed volume of standard (5 µL in the protocol). A sample
# loaded with another volume (e.g., 2.5 µL + 2.5 µL phosphate
# buffer) brings proportionally less LOOH to the well: the result
# is multiplied by
#   Volume factor = V standard / V sample,
# and by the dilution factor if the extract was diluted before the
# assay.


## Microplate reader end-point import (before / after Fe(II)) --------------
# Same two export layouts as the Proteins module:
#   (a) a table whose headers contain the well coordinates,
#       e.g., "Abs (A01)", with one row of end-point values;
#   (b) a plate matrix (rows A-H, columns 1-12).

looh_read_sheet_text <- function(file, sheet) {
  suppressMessages(
    read_raw_sheet(file, sheet)
  )
}


looh_parse_well_header_table <- function(raw) {
  m <- as.matrix(raw)
  pattern <- "\\([A-H](0[1-9]|1[0-2])\\)"

  if (nrow(m) < 2) {
    return(NULL)
  }

  for (i in seq_len(nrow(m) - 1)) {
    header <- trimws(m[i, ])
    is_well <- !is.na(well_from_header(header))

    if (!any(is_well)) {
      next
    }

    cols <- which(is_well)
    wells <- well_from_header(header[cols])

    if (anyDuplicated(wells)) {
      next
    }

    below <- m[(i + 1):nrow(m), cols, drop = FALSE]
    has_value <- apply(
      below,
      1,
      function(r) any(!is.na(to_numeric(r)))
    )

    if (!any(has_value)) {
      next
    }

    first_row <- which(has_value)[1]

    note <- ""
    if (sum(has_value) > 1) {
      note <- paste0(
        sum(has_value),
        " data rows were found; only the first one was used ",
        "(end-point reading expected)."
      )
    }

    return(
      list(
        values = data.frame(
          Well = wells,
          Absorbance = to_numeric(below[first_row, ]),
          stringsAsFactors = FALSE
        ),
        format = "Table with well coordinates in headers",
        note = note
      )
    )
  }

  NULL
}


looh_parse_plate_matrix <- function(raw) {
  m <- as.matrix(raw)
  nr <- nrow(m)
  nc <- ncol(m)

  if (nr < 9 || nc < 13) {
    return(NULL)
  }

  for (rr in 1:(nr - 8)) {
    for (cc in 2:(nc - 11)) {
      header <- to_numeric(m[rr, cc:(cc + 11)])

      if (anyNA(header) || !all(header == 1:12)) {
        next
      }

      row_labels <- toupper(trimws(m[(rr + 1):(rr + 8), cc - 1]))

      if (!identical(unname(row_labels), PLATE_ROWS)) {
        next
      }

      block <- m[(rr + 1):(rr + 8), cc:(cc + 11)]

      values <- data.frame(
        Well = paste0(
          rep(PLATE_ROWS, times = 12),
          rep(PLATE_COLUMNS, each = 8)
        ),
        Absorbance = to_numeric(as.vector(block)),
        stringsAsFactors = FALSE
      )

      values <- values[!is.na(values$Absorbance), , drop = FALSE]

      if (nrow(values) == 0) {
        next
      }

      return(
        list(
          values = values,
          format = "Plate matrix (rows A-H, columns 1-12)",
          note = ""
        )
      )
    }
  }

  NULL
}


looh_import_endpoint <- function(
  file,
  plate_long
) {
  # sheets "absorbance" first, plate layout sheets ("Layout") last
  sheets <- endpoint_sheet_order(data_file_sheets(file))

  parsed <- NULL

  for (sheet in sheets) {
    raw <- looh_read_sheet_text(file, sheet)

    if (nrow(raw) == 0 || ncol(raw) == 0) {
      next
    }

    parsed <- looh_parse_well_header_table(raw)

    if (is.null(parsed)) {
      parsed <- looh_parse_plate_matrix(raw)
    }

    if (!is.null(parsed)) {
      parsed$sheet <- sheet
      break
    }
  }

  if (is.null(parsed)) {
    stop(
      "Could not find end-point absorbance values. Supported layouts: ",
      "a table with well coordinates in the headers (e.g., 'Abs (A01)') ",
      "or a 96-well plate matrix (rows A-H, columns 1-12)."
    )
  }

  values <- parsed$values |>
    filter(!is.na(Absorbance))

  layout_wells <- plate_long |>
    filter(!is.na(SampleID)) |>
    pull(Well)

  missing_from_file <- setdiff(layout_wells, values$Well)

  if (length(missing_from_file) > 0) {
    stop(
      "Wells present in the layout but missing from the file: ",
      paste(missing_from_file, collapse = ", ")
    )
  }

  ignored_wells <- setdiff(values$Well, layout_wells)

  data_long <- values |>
    filter(Well %in% layout_wells) |>
    left_join(plate_long, by = "Well") |>
    select(Well, SampleID, Absorbance) |>
    arrange(Well)

  list(
    data_long = data_long,
    sheet = parsed$sheet,
    format = parsed$format,
    n_measured = nrow(values),
    n_used = nrow(data_long),
    ignored_wells = ignored_wells,
    note = parsed$note
  )
}


# Combines the "before Fe(II)" and "after Fe(II)" readings of one
# plate and calculates Delta Abs = after - before for every well.
looh_combine_readings <- function(before, after) {
  combined <- before$data_long |>
    rename(Abs_before_FeII = Absorbance) |>
    inner_join(
      after$data_long |>
        select(Well, Abs_after_FeII = Absorbance),
      by = "Well"
    ) |>
    mutate(Delta_Abs = Abs_after_FeII - Abs_before_FeII) |>
    select(Well, SampleID, Abs_before_FeII, Abs_after_FeII, Delta_Abs) |>
    arrange(Well)

  if (nrow(combined) != nrow(before$data_long) ||
    nrow(combined) != nrow(after$data_long)) {
    stop(
      "The 'before Fe(II)' and 'after Fe(II)' files do not contain ",
      "the same wells."
    )
  }

  combined
}


# Wide format: one row per reading (before, after, Delta),
# one column per well.
looh_to_wide_format <- function(data_long) {
  data_long |>
    select(Well, Abs_before_FeII, Abs_after_FeII, Delta_Abs) |>
    pivot_longer(
      cols = -Well,
      names_to = "Reading",
      values_to = "Absorbance"
    ) |>
    mutate(
      Reading = factor(
        Reading,
        levels = c("Abs_before_FeII", "Abs_after_FeII", "Delta_Abs")
      )
    ) |>
    pivot_wider(
      names_from = Well,
      values_from = Absorbance
    ) |>
    arrange(Reading) |>
    mutate(Reading = as.character(Reading))
}


## Calibration curve (TBH) -------------------------------------------------
# The regression is fitted on the INDIVIDUAL wells:
#   Corrected Delta Abs = Delta Abs (well) - mean Delta Abs (Blank)
#   Corrected Delta Abs = slope x [TBH in the tube] + intercept
# The Blank wells can be included as the 0 µM point.

looh_build_calibration_points <- function(cal_long) {
  cal_long |>
    filter(!is.na(SampleID)) |>
    mutate(
      Type = ifelse(SampleID == "Blank", "Blank", "Standard"),
      TBH_tube_uM = looh_parse_concentration(SampleID)
    ) |>
    select(
      Well,
      SampleID,
      Type,
      TBH_tube_uM,
      Abs_before_FeII,
      Abs_after_FeII,
      Delta_Abs
    ) |>
    arrange(TBH_tube_uM, Well)
}


looh_fit_calibration <- function(
  points,
  include_blank = TRUE
) {
  blanks <- points |>
    filter(Type == "Blank", !is.na(Delta_Abs))

  if (nrow(blanks) == 0) {
    stop("At least one Blank well must remain in the calibration curve.")
  }

  mean_blank <- mean(blanks$Delta_Abs)

  # The regression is fitted on the individual wells (standards, and
  # Blank wells as the 0 µM point when include_blank = TRUE).
  pts <- points |>
    mutate(
      Corrected_Delta_Abs = Delta_Abs - mean_blank,
      In_fit = !is.na(Corrected_Delta_Abs) &
        !is.na(TBH_tube_uM) &
        (Type == "Standard" | include_blank)
    )

  fit_data <- pts |>
    filter(In_fit)

  if (n_distinct(fit_data$TBH_tube_uM) < 2) {
    stop(
      "At least two distinct concentrations are required ",
      "to fit the calibration curve."
    )
  }

  model <- lm(
    Corrected_Delta_Abs ~ TBH_tube_uM,
    data = fit_data
  )

  slope <- unname(coef(model)[2])
  intercept <- unname(coef(model)[1])
  r2 <- summary(model)$r.squared

  pts <- pts |>
    mutate(Back_calculated_TBH_uM = (Corrected_Delta_Abs - intercept) / slope)

  list(
    ok = TRUE,
    points = pts,
    mean_blank = mean_blank,
    slope = slope,
    intercept = intercept,
    r2 = r2,
    n_points = nrow(fit_data),
    min_conc = min(fit_data$TBH_tube_uM),
    max_conc = max(fit_data$TBH_tube_uM)
  )
}


looh_plot_calibration <- function(fit, main = "TBH calibration curve (LOOH assay)") {
  pts <- fit$points |> filter(!is.na(Corrected_Delta_Abs))
  sign_txt <- ifelse(fit$intercept < 0, "-", "+")
  p <- ggplot2::ggplot() +
    ggplot2::geom_abline(intercept = fit$intercept, slope = fit$slope, linewidth = gg_lw(2), colour = "#2c7fb8")
  p <- gg_calibration_points(p, pts, "TBH_tube_uM", "Corrected_Delta_Abs") +
    gg_corner_text(paste0(sprintf("y = %.6f x %s %.4f", fit$slope, sign_txt, abs(fit$intercept)), "\n",
                          sprintf("R\u00b2 = %.4f", fit$r2))) +
    ggplot2::labs(title = main, x = "TBH concentration in the tubes (\u00b5M)", y = "\u0394Abs (blank-corrected)") +
    beatox_theme_default() +
    ggplot2::theme(legend.position = "bottom")
  label <- paste0(
    "Well ", pts$Well, " (", pts$SampleID, ")", ifelse(pts$In_fit, "", " - not in the regression"),
    "\nTBH (tube): ", pts$TBH_tube_uM, " \u00b5M",
    "\n\u0394Abs: ", sprintf("%.4f", pts$Delta_Abs),
    "\nBlank-corrected \u0394Abs: ", sprintf("%.4f", pts$Corrected_Delta_Abs)
  )
  beatox_plot(p, hover_df(pts$TBH_tube_uM, pts$Corrected_Delta_Abs, label, key = pts$Well))
}


## TBH equivalents of the samples ------------------------------------------

looh_calculate_tbh_one <- function(
  sample_long,
  fit,
  sample_table,
  standard_volume
) {
  if (is.null(standard_volume) || is.na(standard_volume) ||
    standard_volume <= 0) {
    stop("The volume of standard loaded in the wells must be greater than zero.")
  }

  if (is.na(fit$slope) || fit$slope <= 0) {
    stop("The calibration slope must be positive.")
  }

  blank_rows <- sample_long |>
    filter(SampleID == "Blank", !is.na(Delta_Abs))

  if (nrow(blank_rows) > 0) {
    mean_blank <- mean(blank_rows$Delta_Abs)
    blank_source <- "Blank wells of the plate"
  } else {
    mean_blank <- fit$mean_blank
    blank_source <- paste0(
      "Blank wells of the plate of the calibration curve ",
      "(no Blank on this plate)"
    )
  }

  sample_wells <- sample_long |>
    filter(looh_is_sample(SampleID))

  if (nrow(sample_wells) == 0) {
    stop("No sample wells are available.")
  }

  checked <- validate_sample_table(sample_table, unique(sample_wells$SampleID))

  replicates <- sample_wells |>
    left_join(
      checked |>
        select(
          SampleID,
          Sample_volume_uL = all_of("Sample volume (\u00b5L)"),
          Dilution_factor = `Dilution factor used`
        ),
      by = "SampleID"
    ) |>
    mutate(
      Mean_Blank_Delta_Abs = mean_blank,
      Corrected_Delta_Abs = Delta_Abs - mean_blank,
      TBH_from_curve_uM = (Corrected_Delta_Abs - fit$intercept) / fit$slope,
      Volume_factor = standard_volume / Sample_volume_uL,
      Status = range_status(TBH_from_curve_uM, fit$min_conc, fit$max_conc),
      "TBH equivalents (\u00b5M)" = TBH_from_curve_uM * Volume_factor * Dilution_factor
    ) |>
    select(
      Well,
      SampleID,
      Abs_before_FeII,
      Abs_after_FeII,
      Delta_Abs,
      Mean_Blank_Delta_Abs,
      Corrected_Delta_Abs,
      TBH_from_curve_uM,
      Status,
      Sample_volume_uL,
      Volume_factor,
      Dilution_factor,
      all_of("TBH equivalents (\u00b5M)")
    ) |>
    arrange(SampleID, well_rank(Well))

  list(
    replicates = replicates,
    info = list(
      mean_blank = mean_blank,
      blank_source = blank_source,
      slope = fit$slope,
      intercept = fit$intercept,
      r2 = fit$r2,
      min_conc = fit$min_conc,
      max_conc = fit$max_conc,
      standard_volume = standard_volume
    )
  )
}


looh_create_mean_results <- function(replicate_results, include_outside = FALSE) {
  mean_by_sample(
    replicate_results,
    value_col = "TBH equivalents (\u00b5M)",
    mean_name = "Mean TBH equivalents (\u00b5M)",
    sd_name = "SD TBH equivalents (\u00b5M)",
    include_outside = include_outside,
    keep_first = c("Sample_volume_uL", "Dilution_factor")
  )
}


## LOOH concentration normalized to proteins -------------------------------
#   LOOH (µmol TBH/mg proteins) =
#     TBH equivalents (µM = µmol/L) / ([proteins] (mg/mL = g/L) x 10^3)
#   LOOH (nmol TBH/mg proteins) = LOOH (µmol TBH/mg proteins) x 10^3

looh_normalise_to_proteins <- function(mean_results, protein_source) {
  attached <- attach_proteins(
    mean_results |>
      select(
        SampleID,
        N_used,
        all_of("Mean TBH equivalents (\u00b5M)"),
        all_of("SD TBH equivalents (\u00b5M)")
      ),
    protein_source
  )
  attached$data <- attached$data |>
    mutate(
      "LOOH (\u00b5mol TBH/mg proteins)" =
        .data[["Mean TBH equivalents (\u00b5M)"]] /
          (`Protein concentration (mg/mL)` * 1000),
      `LOOH (nmol TBH/mg proteins)` = .data[["LOOH (\u00b5mol TBH/mg proteins)"]] * 1000,
      `SD LOOH (nmol TBH/mg proteins)` =
        .data[["SD TBH equivalents (\u00b5M)"]] / `Protein concentration (mg/mL)`
    )
  attached
}


# TBH equivalents of the samples of one or several plates: each plate is
# corrected with its own Blank wells.
#   fit       : one calibration curve (looh_fit_calibration()), or a list
#               of curves named by the number of their plate
#   curve_for : with a list of curves, plate of the curve used by each
#               plate (see curve_assignment())
looh_calculate_tbh <- function(sample_long, fit, sample_table, standard_volume, curve_for = NULL) {
  if (!is.null(fit$slope)) {
    res <- plate_apply(sample_long, looh_calculate_tbh_one,
      fit = fit,
      sample_table = sample_table, standard_volume = standard_volume
    )
  } else {
    if (is.null(curve_for)) stop("'curve_for' is needed with several calibration curves.")
    one <- function(d, sample_table, standard_volume) {
      p <- plate_of(d$Well[1])
      f <- fit[[as.character(curve_for[p])]]
      if (is.null(f)) stop("No calibration curve for this plate.")
      r <- looh_calculate_tbh_one(d, f, sample_table, standard_volume)
      r$info$curve <- paste0("Plate ", curve_for[p])
      r
    }
    res <- plate_apply(sample_long, one, sample_table = sample_table, standard_volume = standard_volume)
  }
  res$replicates <- res$replicates |> arrange(SampleID, well_rank(Well))
  res
}


# Imports the LOOH files: one file before and one file after Fe(II) for
# each plate (every plate may hold blanks, standards and samples).
# Returns list(raw, labels, n_plates, all_long, cal_long, smp_long)
# (Delta Abs per well; cal_long: blanks and standards of the plates with
# standards; smp_long: blanks and samples of the plates with samples).
looh_import_plates <- function(before, after, sp) {
  nn <- sp$n()
  plate_txt <- function(k) if (nn > 1) paste0(" - plate ", k) else ""
  import_one <- function(path, plate_long, label) {
    tryCatch(
      looh_import_endpoint(file = path, plate_long = plate_long),
      error = function(e) stop(paste0(label, ": ", conditionMessage(e)), call. = FALSE)
    )
  }
  labels <- character(0)
  raw <- list()
  parts <- list()
  for (k in seq_len(nn)) {
    kb <- paste0("before_", k)
    ka <- paste0("after_", k)
    labels[[kb]] <- paste0("Data file (before Fe(II))", plate_txt(k))
    labels[[ka]] <- paste0("Data file (after Fe(II))", plate_txt(k))
    raw[[kb]] <- import_one(before[[k]], sp$long_k(k), labels[[kb]])
    raw[[ka]] <- import_one(after[[k]], sp$long_k(k), labels[[ka]])
    comb <- tryCatch(
      looh_combine_readings(raw[[kb]], raw[[ka]]),
      error = function(e) stop(paste0("Plate", if (nn > 1) paste0(" ", k) else "", ": ", conditionMessage(e)), call. = FALSE)
    )
    comb$Well <- plate_well(k, comb$Well, nn)
    parts[[k]] <- comb
  }
  all_long <- bind_rows(parts)
  std <- looh_standard_plates(all_long)
  list(
    raw = raw,
    labels = labels,
    n_plates = nn,
    all_long = all_long,
    cal_long = bind_rows(lapply(std, function(p) looh_calibration_rows(all_long, p))),
    smp_long = looh_sample_rows(all_long)
  )
}


## Plates with blanks, standards and samples --------------------------------
# Every plate may hold blanks, standards and samples. Each plate with
# standards gives a calibration curve (its blanks and standards); the
# samples of each plate are calculated with the curve of their own plate,
# or of another plate when they have no standards (see the Proteins
# module).

# Numbers of the plates whose data contain standards.
looh_standard_plates <- function(data) {
  sort(unique(plate_of(data$Well[looh_is_standard(data$SampleID)])))
}

# Blank and standard wells of one plate (calibration curve of the plate).
looh_calibration_rows <- function(data, plate) {
  data[
    plate_of(data$Well) == plate & !is.na(data$SampleID) &
      (data$SampleID == "Blank" | looh_is_standard(data$SampleID)),
    , drop = FALSE
  ]
}

# Blank and sample wells of the plates that contain samples (the
# standards are removed).
looh_sample_rows <- function(data) {
  d <- data[!looh_is_standard(data$SampleID), , drop = FALSE]
  with_samples <- unique(plate_of(d$Well[looh_is_sample(d$SampleID)]))
  d[plate_of(d$Well) %in% with_samples, , drop = FALSE]
}

# Calibration points of every curve (list named by plate number).
looh_all_calibration_points <- function(cal_long) {
  plates <- looh_standard_plates(cal_long)
  setNames(
    lapply(plates, function(p) {
      looh_build_calibration_points(cal_long[plate_of(cal_long$Well) == p, , drop = FALSE])
    }),
    as.character(plates)
  )
}

# Parameters of the calibration curve(s): Parameter, Value, Unit for one
# curve; one column per curve otherwise (with the plates that use it).
looh_cal_params_table <- function(fits, curve_for = NULL) {
  rows <- c(
    "Slope (a)", "Intercept (b)", "R\u00b2", "Number of points in the regression",
    "Mean Blank \u0394Abs (plate of the curve)",
    "Calibration range - minimum", "Calibration range - maximum"
  )
  units <- c("a.u./\u00b5M", "a.u.", "", "wells", "a.u.", "\u00b5M of TBH (tubes)", "\u00b5M of TBH (tubes)")
  vals <- function(f) c(signif(f$slope, 6), signif(f$intercept, 6), round(f$r2, 4), f$n_points,
                        signif(f$mean_blank, 6), f$min_conc, f$max_conc)
  if (length(fits) == 1) {
    return(data.frame(Parameter = rows, Value = vals(fits[[1]]), Unit = units, stringsAsFactors = FALSE))
  }
  out <- data.frame(Parameter = c(rows, "Used for plate(s)"), Unit = c(units, ""), stringsAsFactors = FALSE)
  for (p in names(fits)) {
    used <- if (is.null(curve_for)) p else paste(which(curve_for == as.integer(p)), collapse = ", ")
    out[[paste0("Curve - plate ", p)]] <- c(as.character(vals(fits[[p]])), used)
  }
  out
}

# Calibration wells of the curve(s), with the plate of the curve when
# there are several.
looh_cal_points_table <- function(fits) {
  if (length(fits) == 1) return(fits[[1]]$points)
  bind_rows(lapply(names(fits), function(p) {
    data.frame(Curve = paste0("Plate ", p), fits[[p]]$points, check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
