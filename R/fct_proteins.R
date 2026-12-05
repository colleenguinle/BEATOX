# Proteins (Bradford assay) - calculation functions ========================
# All function names, reactive values and input/output ids
# specific to this module use the "prot_" prefix.


## Plate layout validation -------------------------------------------------

prot_parse_concentration <- function(sample_id) {
  conc <- rep(NA_real_, length(sample_id))
  is_blank <- !is.na(sample_id) & sample_id == "Blank"
  is_std <- !is.na(sample_id) & str_detect(sample_id, PROT_STD_PATTERN)
  conc[is_blank] <- 0
  conc[is_std] <- to_numeric(str_remove(sample_id[is_std], "^Std"))
  conc
}


# plate_type:
#   "plate"       : plate of the application (tab 01), which may hold
#                   blanks, standards and samples together. A plate with
#                   standards is the plate of a calibration curve (its
#                   blanks and standards are checked as a calibration
#                   plate); a plate without standards uses the curve of
#                   another plate.
#   "calibration" : blanks and standards only.
#   "samples"     : blanks and samples only.
prot_validate_plate <- function(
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

  is_blank <- assigned$SampleID == "Blank"
  is_std <- str_detect(assigned$SampleID, PROT_STD_PATTERN)

  notes <- character(0)

  if (plate_type == "plate") {
    has_std <- any(is_std)
    has_smp <- any(!is_blank & !is_std)
    if (!has_std && !has_smp) {
      stop("The plate contains only Blank wells: add standards (Std...) and/or samples.")
    }
    out <- list(
      type = plate_type,
      assigned_wells = nrow(assigned),
      blank_wells = sum(is_blank),
      standard_wells = sum(is_std),
      sample_wells = sum(!is_blank & !is_std),
      distinct_samples = length(unique(assigned$SampleID[!is_blank & !is_std])),
      notes = notes
    )
    if (has_std) {
      cal_long <- plate_long
      keep <- !is.na(cal_long$SampleID) &
        (cal_long$SampleID == "Blank" | str_detect(cal_long$SampleID, PROT_STD_PATTERN))
      cal_long$SampleID[!keep] <- NA_character_
      cal <- tryCatch(
        prot_validate_plate(cal_long, "calibration"),
        error = function(e) stop("Calibration curve of this plate: ", conditionMessage(e), call. = FALSE)
      )
      out$distinct_standards <- cal$distinct_standards
      out$concentrations <- cal$concentrations
    } else if (!any(is_blank)) {
      out$notes <- paste0(
        "No Blank well on this plate: the mean Blank of the plate of its ",
        "calibration curve will be used."
      )
    }
    return(out)
  }

  if (plate_type == "calibration") {
    if (!any(is_blank)) {
      stop("The plate of a calibration curve must contain at least one Blank well.")
    }

    standard_ids <- unique(assigned$SampleID[is_std])

    if (length(standard_ids) < 2) {
      stop(
        "The plate of a calibration curve must contain at least two distinct ",
        "standards (e.g., Std0.2, Std0.4, ...)."
      )
    }

    unknown_ids <- unique(assigned$SampleID[!is_blank & !is_std])

    if (length(unknown_ids) > 0) {
      stop(
        "Unrecognized IDs on the calibration plate: ",
        paste(unknown_ids, collapse = ", "),
        ". Use 'Blank' and 'Std<concentration>' (e.g., Std0.2)."
      )
    }

    standard_conc <- prot_parse_concentration(standard_ids)

    if (anyNA(standard_conc) || anyDuplicated(standard_conc)) {
      stop(
        "Standard names must correspond to distinct concentrations ",
        "(e.g., Std0.2, Std0.4, Std1.0)."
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

  if (sum(!is_blank) == 0) {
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
    sample_wells = sum(!is_blank),
    distinct_samples = length(unique(assigned$SampleID[!is_blank])),
    notes = notes
  )
}


prot_print_plate_status <- function(validation) {
  if (is.null(validation)) {
    cat("Plate layout has not been validated yet.")
    return(invisible(NULL))
  }

  cat("Assigned wells:", validation$assigned_wells, "\n")
  cat("Blank wells:", validation$blank_wells, "\n")

  if (validation$type == "plate") {
    cat("Standard wells:", validation$standard_wells, "\n")
    if (validation$standard_wells > 0) {
      cat("Standard concentrations (mg/mL):", validation$concentrations, "\n")
    }
    cat("Sample wells:", validation$sample_wells, "\n")
    cat("Distinct samples:", validation$distinct_samples, "\n")
  } else if (validation$type == "calibration") {
    cat("Standard wells:", validation$standard_wells, "\n")
    cat("Distinct standards:", validation$distinct_standards, "\n")
    cat(
      "Standard concentrations (mg/mL):",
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


## Microplate reader end-point import --------------------------------------
# Two export layouts are supported:
#   (a) a table whose headers contain the well coordinates,
#       e.g., "Abs (A01)", with one row of end-point values;
#   (b) a plate matrix (rows A-H, columns 1-12).

prot_read_sheet_text <- function(file, sheet) {
  suppressMessages(
    read_raw_sheet(file, sheet)
  )
}


prot_parse_well_header_table <- function(raw) {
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
        "(end-point assay expected)."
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
        header_row = i,
        note = note
      )
    )
  }

  NULL
}


prot_parse_plate_matrix <- function(raw) {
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
          header_row = rr,
          note = ""
        )
      )
    }
  }

  NULL
}


prot_import_endpoint <- function(
  file,
  plate_long
) {
  # sheets "absorbance" first, plate layout sheets ("Layout") last
  sheets <- endpoint_sheet_order(data_file_sheets(file))

  parsed <- NULL

  for (sheet in sheets) {
    raw <- prot_read_sheet_text(file, sheet)

    if (nrow(raw) == 0 || ncol(raw) == 0) {
      next
    }

    parsed <- prot_parse_well_header_table(raw)

    if (is.null(parsed)) {
      parsed <- prot_parse_plate_matrix(raw)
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


# Wide format: one row of end-point readings, one column per well -
# the end-point equivalent of the AChE and GST modules' "Wide format"
# (there, each row is a kinetic time point; here there is a single
# end-point reading, so wells become the columns of a single row).
prot_to_wide_format <- function(data_long) {
  data_long |>
    select(Well, Absorbance) |>
    pivot_wider(
      names_from = Well,
      values_from = Absorbance
    )
}


## Calibration curve -------------------------------------------------------

prot_build_calibration_points <- function(cal_long) {
  cal_long |>
    filter(!is.na(SampleID)) |>
    mutate(
      Type = ifelse(SampleID == "Blank", "Blank", "Standard"),
      Concentration_mg_mL = prot_parse_concentration(SampleID)
    ) |>
    select(
      Well,
      SampleID,
      Type,
      Concentration_mg_mL,
      Absorbance
    ) |>
    arrange(Concentration_mg_mL, Well)
}


# Blank-corrected calibration curve:
#   (Absorbance - mean Blank) = slope x concentration + intercept
prot_fit_calibration <- function(
  points,
  include_blank = FALSE
) {
  blanks <- points |>
    filter(Type == "Blank")

  if (nrow(blanks) == 0) {
    stop("At least one Blank well must remain in the calibration curve.")
  }

  mean_blank <- mean(blanks$Absorbance, na.rm = TRUE)

  pts <- points |>
    mutate(
      Corrected_Absorbance = Absorbance - mean_blank,
      In_fit = Type == "Standard" | include_blank
    )

  fit_data <- pts |>
    filter(
      In_fit,
      !is.na(Corrected_Absorbance),
      !is.na(Concentration_mg_mL)
    )

  if (n_distinct(fit_data$Concentration_mg_mL) < 2) {
    stop(
      "At least two distinct concentrations are required ",
      "to fit the calibration curve."
    )
  }

  model <- lm(
    Corrected_Absorbance ~ Concentration_mg_mL,
    data = fit_data
  )

  slope <- unname(coef(model)[2])
  intercept <- unname(coef(model)[1])
  # exact fit (R2 = 1, simulated data only): no warning needed
  r2 <- suppressWarnings(summary(model)$r.squared)

  pts <- pts |>
    mutate(
      Back_calculated_mg_mL = (Corrected_Absorbance - intercept) / slope
    )

  list(
    ok = TRUE,
    points = pts,
    mean_blank = mean_blank,
    slope = slope,
    intercept = intercept,
    r2 = r2,
    n_points = nrow(fit_data),
    min_conc = min(fit_data$Concentration_mg_mL),
    max_conc = max(fit_data$Concentration_mg_mL)
  )
}


# Points of a calibration curve: filled = used in the regression, open =
# not used (gray). Keys of the tooltips: wells (context menu).
gg_calibration_points <- function(p, d, x, y, used_label = "Standards used", unused_label = "Standards not used") {
  d$status <- factor(ifelse(d$In_fit, used_label, unused_label), levels = c(used_label, unused_label))
  p + ggplot2::geom_point(
    data = d, ggplot2::aes(x = .data[[x]], y = .data[[y]], shape = status, colour = status),
    size = gg_point(1.6), stroke = 1.3
  ) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(19, 1), c(used_label, unused_label)), drop = FALSE, name = NULL) +
    ggplot2::scale_colour_manual(values = stats::setNames(c("#08306b", "#999999"), c(used_label, unused_label)),
                                 drop = FALSE, name = NULL)
}


prot_plot_calibration <- function(fit, main = "Bradford calibration curve") {
  pts <- fit$points
  sign_txt <- ifelse(fit$intercept < 0, "-", "+")
  p <- ggplot2::ggplot() +
    ggplot2::geom_abline(intercept = fit$intercept, slope = fit$slope, linewidth = gg_lw(2), colour = "#2c7fb8")
  p <- gg_calibration_points(p, pts, "Concentration_mg_mL", "Corrected_Absorbance") +
    gg_corner_text(paste0(sprintf("y = %.4f x %s %.4f", fit$slope, sign_txt, abs(fit$intercept)), "\n",
                          sprintf("R\u00b2 = %.4f", fit$r2))) +
    ggplot2::labs(title = main, x = "BSA concentration (mg/mL)", y = "Absorbance (blank-corrected)") +
    beatox_theme_default() +
    ggplot2::theme(legend.position = "bottom")
  label <- paste0(
    "Well ", pts$Well, " (", pts$SampleID, ")", ifelse(pts$In_fit, "", " - not in the regression"),
    "\nBSA: ", pts$Concentration_mg_mL, " mg/mL",
    "\nAbsorbance: ", sprintf("%.4f", pts$Absorbance),
    "\nBlank-corrected: ", sprintf("%.4f", pts$Corrected_Absorbance)
  )
  beatox_plot(p, hover_df(pts$Concentration_mg_mL, pts$Corrected_Absorbance, label, key = pts$Well))
}


## Protein concentration ---------------------------------------------------

prot_sample_ids <- function(plate_long) {
  ids <- plate_long$SampleID
  ids <- ids[!is.na(ids) & ids != "Blank" & !str_detect(coalesce(ids, ""), PROT_STD_PATTERN)]
  unique(ids)
}


# [Proteins] (mg/mL of the pure extract) =
#   ((Abs sample - mean Abs Blank) - intercept) / slope x dilution factor
# The dilution factor of each sample comes from the sample table of
# tab 01. Plate Layout.
prot_calculate_protein_one <- function(
  sample_long,
  fit,
  sample_table
) {
  if (is.na(fit$slope) || fit$slope <= 0) {
    stop("The calibration slope must be positive.")
  }

  blank_rows <- sample_long |>
    filter(SampleID == "Blank")

  if (nrow(blank_rows) > 0) {
    mean_blank <- mean(blank_rows$Absorbance, na.rm = TRUE)
    blank_source <- "Blank wells of the plate"
  } else {
    mean_blank <- fit$mean_blank
    blank_source <- paste0(
      "Blank wells of the plate of the calibration curve ",
      "(no Blank on this plate)"
    )
  }

  if (is.na(mean_blank)) {
    stop("The mean Blank absorbance could not be calculated.")
  }

  sample_wells <- sample_long |>
    filter(
      SampleID != "Blank",
      !str_detect(SampleID, PROT_STD_PATTERN)
    )

  if (nrow(sample_wells) == 0) {
    stop("No sample wells are available.")
  }

  checked <- validate_sample_table(sample_table, unique(sample_wells$SampleID))

  replicates <- sample_wells |>
    left_join(
      checked |>
        select(SampleID, `Dilution factor` = `Dilution factor used`),
      by = "SampleID"
    ) |>
    mutate(
      Mean_Blank_Absorbance = mean_blank,
      Corrected_Absorbance = Absorbance - mean_blank,
      `Protein concentration read on curve (mg/mL)` =
        (Corrected_Absorbance - fit$intercept) / fit$slope,
      Status = range_status(
        `Protein concentration read on curve (mg/mL)`, fit$min_conc, fit$max_conc
      ),
      `Protein concentration (mg/mL)` =
        `Protein concentration read on curve (mg/mL)` * `Dilution factor`
    ) |>
    select(
      Well,
      SampleID,
      Absorbance,
      Mean_Blank_Absorbance,
      Corrected_Absorbance,
      `Protein concentration read on curve (mg/mL)`,
      Status,
      `Dilution factor`,
      `Protein concentration (mg/mL)`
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
      max_conc = fit$max_conc
    )
  )
}


# Mean of the technical replicates of each sample. The column
# 'Mean protein concentration (mg/mL)' is the one read by the other
# modules when this table is imported as a protein file.
prot_create_mean_results <- function(replicate_results, include_outside = FALSE) {
  mean_by_sample(
    replicate_results,
    value_col = "Protein concentration (mg/mL)",
    mean_name = "Mean protein concentration (mg/mL)",
    sd_name = "SD protein concentration (mg/mL)",
    include_outside = include_outside,
    keep_first = "Dilution factor"
  )
}


# Mean protein concentrations in the format used by the other modules
prot_means_for_normalisation <- function(replicate_results, include_outside = FALSE) {
  if (is.null(replicate_results)) {
    return(NULL)
  }
  out <- prot_create_mean_results(replicate_results, include_outside) |>
    select(SampleID, `Mean protein concentration (mg/mL)`)
  names(out)[2] <- PROTEIN_VALUE_COLUMN
  out
}


# Protein concentrations of the samples of one or several plates: each
# plate is corrected with its own Blank wells.
#   fit       : one calibration curve (prot_fit_calibration()), or a list
#               of curves named by the number of their plate ("1", "3")
#   curve_for : with a list of curves, number of the plate of the curve
#               used by each plate (see curve_assignment())
prot_calculate_protein_concentration <- function(sample_long, fit, sample_table, curve_for = NULL) {
  if (!is.null(fit$slope)) {
    res <- plate_apply(sample_long, prot_calculate_protein_one, fit = fit, sample_table = sample_table)
  } else {
    if (is.null(curve_for)) stop("'curve_for' is needed with several calibration curves.")
    one <- function(d, sample_table) {
      p <- plate_of(d$Well[1])
      f <- fit[[as.character(curve_for[p])]]
      if (is.null(f)) stop("No calibration curve for this plate.")
      r <- prot_calculate_protein_one(d, f, sample_table)
      r$info$curve <- paste0("Plate ", curve_for[p])
      r
    }
    res <- plate_apply(sample_long, one, sample_table = sample_table)
  }
  res$replicates <- res$replicates |> arrange(SampleID, well_rank(Well))
  res
}


## Plates with standards, blanks and samples --------------------------------
# Every plate of the module may hold blanks, standards and samples. Each
# plate with standards gives a calibration curve (its blanks and
# standards); the samples of each plate are calculated with the curve of
# their own plate, or of another plate when they have no standards.

# Numbers of the plates whose data contain standards.
prot_standard_plates <- function(data_long) {
  sort(unique(plate_of(data_long$Well[is_standard_name(data_long$SampleID)])))
}

# Blank and standard wells of one plate (calibration curve of the plate).
prot_calibration_rows <- function(data_long, plate) {
  data_long[
    plate_of(data_long$Well) == plate &
      !is.na(data_long$SampleID) &
      (data_long$SampleID == "Blank" | is_standard_name(data_long$SampleID)),
    , drop = FALSE
  ]
}

# Blank and sample wells of the plates that contain samples (the
# standards are removed).
prot_sample_rows <- function(data_long) {
  d <- data_long[!is_standard_name(data_long$SampleID), , drop = FALSE]
  with_samples <- unique(plate_of(d$Well[!is.na(d$SampleID) & d$SampleID != "Blank"]))
  d[plate_of(d$Well) %in% with_samples, , drop = FALSE]
}

# Calibration points of every curve (list named by plate number).
prot_all_calibration_points <- function(data_long) {
  plates <- prot_standard_plates(data_long)
  setNames(
    lapply(plates, function(p) prot_build_calibration_points(prot_calibration_rows(data_long, p))),
    as.character(plates)
  )
}

# Title of a calibration curve (with its plate when there are several).
curve_title <- function(base, plate, n_curves) {
  if (n_curves <= 1) base else paste0(base, " - plate ", plate)
}

# Parameters of the calibration curve(s): Parameter, Value, Unit for one
# curve; one column per curve otherwise (with the plates that use it).
prot_cal_params_table <- function(fits, curve_for = NULL) {
  rows <- c(
    "Slope (a)", "Intercept (b)", "R\u00b2", "Number of points in the regression",
    "Mean Blank absorbance (plate of the curve)",
    "Calibration range - minimum", "Calibration range - maximum"
  )
  units <- c("a.u.\u00b7mL/mg", "a.u.", "", "wells", "a.u.", "mg/mL", "mg/mL")
  vals <- function(f) round(c(f$slope, f$intercept, f$r2, f$n_points, f$mean_blank, f$min_conc, f$max_conc), 4)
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
prot_cal_points_table <- function(fits) {
  if (length(fits) == 1) return(fits[[1]]$points)
  bind_rows(lapply(names(fits), function(p) {
    data.frame(Curve = paste0("Plate ", p), fits[[p]]$points, check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
