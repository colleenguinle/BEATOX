# SOD activity (Paoletti et al., 1986) - calculation functions =============
# All function names, reactive values and input/output ids
# specific to this module use the "sod_" prefix.
# Principle: mercaptoethanol + Mn-EDTA generate superoxide
# anions that oxidize NADH (decrease of A340). SOD removes
# superoxide and therefore inhibits NADH oxidation.
# - Blank1 (with mercaptoethanol): maximal NADH
# oxidation rate = 100 % oxidation = 0 % inhibition.
# - Blank2 (without mercaptoethanol): no superoxide, i.e.,
# background NADH decrease, subtracted from every slope.

SOD_STD_PATTERN <- "^Std[0-9]+([.,][0-9]+)?$"
SOD_BLANK_IDS <- c("Blank1", "Blank2")
SOD_DEFAULT_WINDOW_START <- 4
SOD_DEFAULT_WINDOW_END <- 28
SOD_MIN_WINDOW_POINTS <- 3
SOD_RECOMMENDED_WINDOW_MIN <- 10 # min (Noury 2016: slope over at least 10 min)
SOD_DEFAULT_SAMPLE_VOLUME <- 10 # µL of (diluted) extract per well
SOD_DEFAULT_STANDARD_VOLUME <- 10 # µL of standard solution per well

# Working range of the % inhibition (Noury 2016):
# above 70-80 % inhibition the curve becomes asymptotic and must not
# be used; below ~10 % inhibition the signal is too small to be precise.
SOD_DEFAULT_INHIBITION_MIN <- 10
SOD_DEFAULT_INHIBITION_MAX <- 80

# Suffix used to dose the same extract at several dilutions,
# e.g., T1I1_d32 and T1I1_d64 (dilution linearity check).
SOD_DILUTION_SUFFIX <- "_d[0-9]+([.,][0-9]+)?$"
SOD_DILUTION_TOLERANCE <- 20 # % difference between dilutions


## Nomenclature helpers and plate layout validation ------------------------
# Standards: Std<concentration of the standard solution in U/mL>
# (e.g., Std10, Std7, Std5 ... for the laboratory protocol). The scale
# of the standards cancels out in the result ([SOD] / [SOD]50), as
# long as it is the same for all the standards.

sod_is_standard <- function(sample_id) {
  !is.na(sample_id) & str_detect(coalesce(sample_id, ""), SOD_STD_PATTERN)
}

sod_is_sample <- function(sample_id) {
  !is.na(sample_id) &
    !(sample_id %in% c(SOD_BLANK_IDS, "Blank")) &
    !sod_is_standard(sample_id)
}

sod_parse_concentration <- function(sample_id) {
  conc <- rep(NA_real_, length(sample_id))
  is_std <- sod_is_standard(sample_id)
  conc[is_std] <- to_numeric(str_remove(sample_id[is_std], "^Std"))
  conc
}

sod_sample_ids <- function(plate_long) {
  ids <- plate_long$SampleID
  unique(ids[sod_is_sample(ids)])
}

# Name of the extract without the dilution suffix (T1I1_d32 -> T1I1).
sod_base_name <- function(sample_id) {
  sub(SOD_DILUTION_SUFFIX, "", sample_id)
}


# plate_type: "plate" (plate of the application, which may hold blanks,
# standards and samples; see prot_validate_plate()), "calibration" or
# "samples". Every plate needs Blank1 and Blank2 wells.
sod_validate_plate <- function(
  plate_long,
  plate_type = c("plate", "calibration", "samples")
) {
  plate_type <- match.arg(plate_type)
  plate_label <- switch(
    plate_type,
    plate = "The plate",
    calibration = "The plate of a calibration curve",
    samples = "The sample plate"
  )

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

  if (any(ids == "Blank")) {
    stop(
      "'Blank' is ambiguous for the SOD assay. Use 'Blank1' ",
      "(with mercaptoethanol) or 'Blank2' (without mercaptoethanol)."
    )
  }

  is_b1 <- ids == "Blank1"
  is_b2 <- ids == "Blank2"
  is_std <- sod_is_standard(ids)
  is_smp <- sod_is_sample(ids)

  if (!any(is_b1)) {
    stop(
      plate_label, " must contain at least one Blank1 well ",
      "(with mercaptoethanol: 100 % NADH oxidation reference)."
    )
  }

  if (!any(is_b2)) {
    stop(
      plate_label, " must contain at least one Blank2 well ",
      "(without mercaptoethanol: background correction)."
    )
  }

  notes <- character(0)

  if (sum(is_b1) < 3) {
    notes <- c(
      notes,
      paste0(
        "Only ", sum(is_b1), " Blank1 well(s): at least 3 are recommended, ",
        "because Blank1 is the 100 % oxidation reference of every well of the plate."
      )
    )
  }

  if (plate_type == "plate") {
    if (!any(is_std) && !any(is_smp)) {
      stop("The plate contains only Blank wells: add standards (Std...) and/or samples.")
    }
    out <- list(
      type = plate_type,
      assigned_wells = nrow(assigned),
      blank1_wells = sum(is_b1),
      blank2_wells = sum(is_b2),
      standard_wells = sum(is_std),
      sample_wells = sum(is_smp),
      distinct_samples = length(unique(ids[is_smp])),
      notes = notes
    )
    if (any(is_std)) {
      cal_long <- plate_long
      cal_long$SampleID[sod_is_sample(cal_long$SampleID)] <- NA_character_
      cal <- tryCatch(
        sod_validate_plate(cal_long, "calibration"),
        error = function(e) stop("Calibration curve of this plate: ", conditionMessage(e), call. = FALSE)
      )
      out$distinct_standards <- cal$distinct_standards
      out$concentrations <- cal$concentrations
      out$notes <- unique(c(out$notes, cal$notes))
    }
    if (any(is_smp)) {
      n_per_smp <- table(ids[is_smp])
      if (any(n_per_smp < 2)) {
        out$notes <- c(
          out$notes,
          paste0(
            sum(n_per_smp < 2), " sample(s) with a single well: technical ",
            "replicates (ideally triplicates) are recommended."
          )
        )
      }
    }
    return(out)
  }

  if (plate_type == "calibration") {
    if (any(is_smp)) {
      stop(
        "Unrecognized IDs on the calibration plate: ",
        paste(unique(ids[is_smp]), collapse = ", "),
        ". Use 'Blank1', 'Blank2' and 'Std<U/mL>' (e.g., Std5)."
      )
    }

    standard_ids <- unique(ids[is_std])

    if (length(standard_ids) < 2) {
      stop(
        "The plate of a calibration curve must contain at least two distinct ",
        "standards (e.g., Std10, Std7, Std5, ...)."
      )
    }

    standard_conc <- sod_parse_concentration(standard_ids)

    if (anyNA(standard_conc) || any(standard_conc <= 0) ||
      anyDuplicated(standard_conc)) {
      stop(
        "Standard names must correspond to distinct, strictly positive ",
        "SOD concentrations of the standard solutions (e.g., Std10, Std7)."
      )
    }

    if (length(standard_ids) < 4) {
      notes <- c(
        notes,
        paste0(
          "Fewer than 4 standards: once the standards outside the working ",
          "range of % inhibition are excluded, the calibration curve may ",
          "be poorly constrained."
        )
      )
    }

    n_per_std <- table(ids[is_std])
    if (any(n_per_std < 2)) {
      notes <- c(
        notes,
        paste0(
          "Standards with a single well: ",
          paste(names(n_per_std)[n_per_std < 2], collapse = ", "),
          " (duplicates are recommended)."
        )
      )
    }

    return(
      list(
        type = plate_type,
        assigned_wells = nrow(assigned),
        blank1_wells = sum(is_b1),
        blank2_wells = sum(is_b2),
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

  n_per_smp <- table(ids[is_smp])
  if (any(n_per_smp < 2)) {
    notes <- c(
      notes,
      paste0(
        sum(n_per_smp < 2), " sample(s) with a single well: technical ",
        "replicates (ideally triplicates) are recommended."
      )
    )
  }

  list(
    type = plate_type,
    assigned_wells = nrow(assigned),
    blank1_wells = sum(is_b1),
    blank2_wells = sum(is_b2),
    sample_wells = sum(is_smp),
    distinct_samples = length(unique(ids[is_smp])),
    notes = notes
  )
}


sod_print_plate_status <- function(validation) {
  if (is.null(validation)) {
    cat("Plate layout has not been validated yet.")
    return(invisible(NULL))
  }

  cat("Assigned wells:", validation$assigned_wells, "\n")
  cat("Blank1 wells (with mercaptoethanol):", validation$blank1_wells, "\n")
  cat("Blank2 wells (without mercaptoethanol):", validation$blank2_wells, "\n")

  if (validation$type == "plate") {
    cat("Standard wells:", validation$standard_wells, "\n")
    if (validation$standard_wells > 0) {
      cat("Concentrations of the standard solutions (U std/mL):", validation$concentrations, "\n")
    }
    cat("Sample wells:", validation$sample_wells, "\n")
    cat("Distinct samples:", validation$distinct_samples, "\n")
  } else if (validation$type == "calibration") {
    cat("Standard wells:", validation$standard_wells, "\n")
    cat("Distinct standards:", validation$distinct_standards, "\n")
    cat(
      "Concentrations of the standard solutions (U std/mL):",
      validation$concentrations, "\n"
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
## Dilution factors and sample volumes -------------------------------------
# Shared sample table (section 3b): Dilution_factor and
# Sample_volume_uL for each SampleID of the sample plate.


## Common regression window and per-well slopes ----------------------------

sod_select_window <- function(times, start, end) {
  tt <- sort(unique(times[!is.na(times)]))

  if (length(tt) == 0) {
    stop("No kinetic time points are available.")
  }

  if (is.null(start) || is.null(end) || is.na(start) || is.na(end)) {
    stop("Enter both the start and the end of the regression window.")
  }

  if (start >= end) {
    stop("The start of the regression window must be lower than its end.")
  }

  # The kinetic time points closest to the requested limits are used,
  # because plate reader 'avg. time' values are rarely exact integers.
  i1 <- which.min(abs(tt - start))
  i2 <- which.min(abs(tt - end))

  if (i2 - i1 + 1 < SOD_MIN_WINDOW_POINTS) {
    stop(
      "The regression window must contain at least ",
      SOD_MIN_WINDOW_POINTS, " kinetic time points."
    )
  }

  list(
    ok = TRUE,
    times = tt[i1:i2],
    requested_start = start,
    requested_end = end,
    start = tt[i1],
    end = tt[i2],
    n = i2 - i1 + 1,
    n_available = length(tt),
    min_time = min(tt),
    max_time = max(tt)
  )
}


sod_describe_window <- function(window, label) {
  if (!isTRUE(window$ok)) {
    return(paste0(label, ": ", window$message))
  }
  sprintf(
    "%s: %d kinetic points available (%.2f - %.2f min). Window used: %.2f - %.2f min (%d points).",
    label, window$n_available, window$min_time, window$max_time,
    window$start, window$end, window$n
  )
}


sod_calculate_regression <- function(data_long, window) {
  groups <- data_long |>
    filter(
      !is.na(SampleID),
      Time_min %in% window$times
    ) |>
    group_by(Well, SampleID) |>
    group_split()

  if (length(groups) == 0) {
    stop("No assigned wells are available within the regression window.")
  }

  result <- lapply(groups, function(g) {
    well <- g$Well[1]
    id <- g$SampleID[1]
    g <- g[!is.na(g$Absorbance), , drop = FALSE]

    if (nrow(g) < SOD_MIN_WINDOW_POINTS ||
      length(unique(g$Time_min)) < 2) {
      return(
        data.frame(
          Well = well, SampleID = id,
          Slope = NA_real_, R2 = NA_real_, N = nrow(g),
          stringsAsFactors = FALSE
        )
      )
    }

    model <- lm(Absorbance ~ Time_min, data = g)

    data.frame(
      Well = well,
      SampleID = id,
      Slope = unname(coef(model)[2]),
      R2 = suppressWarnings(summary(model)$r.squared),
      N = nrow(g),
      stringsAsFactors = FALSE
    )
  })

  bind_rows(result) |>
    arrange(well_rank(Well))
}


# R² alert of the kinetic modules; not applied to Blank2 (without
# mercaptoethanol).
sod_flag_r2 <- function(df, r2_threshold) {
  df |>
    mutate(
      R2_OK = kinetic_r2_ok(R2, SampleID, Slope, r2_threshold, exempt = "Blank2"),
      .after = R2
    )
}


# Blank correction shared by both plates.
sod_blank_references <- function(regression_data) {
  blank2 <- regression_data |> filter(SampleID == "Blank2")

  if (nrow(blank2) == 0) {
    stop("At least one Blank2 well (without mercaptoethanol) is required.")
  }

  mean_blank2 <- mean(blank2$Slope, na.rm = TRUE)

  if (is.na(mean_blank2)) {
    stop("The Blank2 slopes could not be calculated.")
  }

  blank1 <- regression_data |> filter(SampleID == "Blank1")

  if (nrow(blank1) == 0) {
    stop("At least one Blank1 well (with mercaptoethanol) is required.")
  }

  reference <- mean(blank1$Slope - mean_blank2, na.rm = TRUE)

  if (is.na(reference) || abs(reference) < .Machine$double.eps) {
    stop(
      "The corrected Blank1 slope (100 % oxidation reference) is zero ",
      "or could not be calculated."
    )
  }

  notes <- character(0)

  if (reference > 0) {
    notes <- c(
      notes,
      paste0(
        "The corrected Blank1 slope is positive, whereas NADH oxidation ",
        "should produce a decrease in absorbance: check the Blank wells."
      )
    )
  }

  list(
    mean_blank2 = mean_blank2,
    reference = reference,
    n_blank1 = sum(!is.na(blank1$Slope)),
    n_blank2 = sum(!is.na(blank2$Slope)),
    notes = notes
  )
}


## Calibration curve: log10[SOD] = a x % inhibition + b --------------------
# Only the standards whose MEAN % inhibition lies within the working
# range [inhibition_min, inhibition_max] are used (Noury 2016: the
# relationship becomes asymptotic above 70-80 % inhibition). The
# regression is fitted on the individual wells of these standards.

sod_fit_calibration <- function(
  regression_data,
  inhibition_min = SOD_DEFAULT_INHIBITION_MIN,
  inhibition_max = SOD_DEFAULT_INHIBITION_MAX
) {
  if (is.null(inhibition_min) || is.na(inhibition_min)) inhibition_min <- SOD_DEFAULT_INHIBITION_MIN
  if (is.null(inhibition_max) || is.na(inhibition_max)) inhibition_max <- SOD_DEFAULT_INHIBITION_MAX

  if (inhibition_min >= inhibition_max) {
    stop("The lower limit of the % inhibition range must be lower than the upper limit.")
  }

  blanks <- sod_blank_references(regression_data)

  pts <- regression_data |>
    mutate(
      Type = case_when(
        SampleID == "Blank1" ~ "Blank1",
        SampleID == "Blank2" ~ "Blank2",
        TRUE ~ "Standard"
      ),
      # Blanks contain no SOD: concentration 0 U/mL
      Concentration_U_mL = ifelse(Type == "Standard", sod_parse_concentration(SampleID), 0),
      Log10_concentration = ifelse(Type == "Standard", log10(Concentration_U_mL), NA_real_),
      Corrected_Slope = Slope - blanks$mean_blank2,
      Inhibition_pct = ifelse(
        Type == "Blank2",
        NA_real_,
        (blanks$reference - Corrected_Slope) / blanks$reference * 100
      )
    )

  standards <- pts |>
    filter(Type == "Standard", is.finite(Inhibition_pct)) |>
    group_by(SampleID, Concentration_U_mL) |>
    summarise(
      N_wells = n(),
      Mean_inhibition_pct = mean(Inhibition_pct),
      .groups = "drop"
    ) |>
    mutate(
      In_working_range = Mean_inhibition_pct >= inhibition_min &
        Mean_inhibition_pct <= inhibition_max,
      Reason = case_when(
        Mean_inhibition_pct > inhibition_max ~
          paste0("Excluded: mean % inhibition > ", inhibition_max, " % (asymptotic part of the curve)"),
        Mean_inhibition_pct < inhibition_min ~
          paste0("Excluded: mean % inhibition < ", inhibition_min, " % (inhibition too small)"),
        TRUE ~ "Used in the curve"
      )
    ) |>
    arrange(desc(Concentration_U_mL))

  pts <- pts |>
    left_join(
      standards |> select(SampleID, In_working_range, Reason),
      by = "SampleID"
    ) |>
    mutate(
      In_fit = Type == "Standard" &
        is.finite(Inhibition_pct) &
        is.finite(Log10_concentration) &
        In_working_range %in% TRUE,
      Reason = case_when(
        Type == "Blank1" ~ "Blank1: 0 % inhibition reference (not in the curve)",
        Type == "Blank2" ~ "Blank2: background correction (not in the curve)",
        !is.finite(Inhibition_pct) ~ "Excluded: no slope",
        TRUE ~ Reason
      )
    ) |>
    select(-In_working_range)

  fit_data <- pts |> filter(In_fit)

  if (n_distinct(fit_data$Concentration_U_mL) < 2) {
    stop(
      "Fewer than two standards have a mean % inhibition between ",
      inhibition_min, " and ", inhibition_max, " %. Widen the working ",
      "range below, or prepare standards giving intermediate % inhibition."
    )
  }

  model <- lm(Log10_concentration ~ Inhibition_pct, data = fit_data)

  slope <- unname(coef(model)[2])
  intercept <- unname(coef(model)[1])
  r2 <- summary(model)$r.squared

  log50 <- slope * 50 + intercept
  sod50 <- 10^log50

  used_std <- standards |> filter(In_working_range)

  pts <- pts |>
    arrange(
      factor(Type, levels = c("Blank2", "Blank1", "Standard")),
      desc(Concentration_U_mL),
      well_rank(Well)
    )

  notes <- blanks$notes

  if (slope <= 0) {
    notes <- c(
      notes,
      "The calibration slope is not positive: the % inhibition should increase with the SOD concentration."
    )
  }

  if (50 < min(used_std$Mean_inhibition_pct) || 50 > max(used_std$Mean_inhibition_pct)) {
    notes <- c(
      notes,
      paste0(
        "50 % inhibition lies outside the % inhibition range of the ",
        "standards used: [SOD] at 50 % inhibition is extrapolated."
      )
    )
  }

  if (nrow(used_std) < 4) {
    notes <- c(
      notes,
      paste0(
        "Only ", nrow(used_std), " standards are used in the curve. ",
        "Standards giving 10-70 % inhibition (lower concentrations) would ",
        "improve the calibration."
      )
    )
  }

  list(
    ok = TRUE,
    points = pts,
    standards = standards,
    mean_blank2 = blanks$mean_blank2,
    reference = blanks$reference,
    slope = slope,
    intercept = intercept,
    r2 = r2,
    n_points = nrow(fit_data),
    n_standards = nrow(used_std),
    log50 = log50,
    sod50 = sod50,
    min_conc = min(used_std$Concentration_U_mL),
    max_conc = max(used_std$Concentration_U_mL),
    min_inhibition = min(used_std$Mean_inhibition_pct),
    max_inhibition = max(used_std$Mean_inhibition_pct),
    inhibition_min = inhibition_min,
    inhibition_max = inhibition_max,
    notes = notes
  )
}


# Display / export version of the calibration wells.
sod_calibration_wells_table <- function(fit) {
  fit$points |>
    transmute(
      Well,
      SampleID,
      `Concentration (U std/mL)` = Concentration_U_mL,
      `log10 [SOD]` = Log10_concentration,
      Slope,
      `Corrected slope` = Corrected_Slope,
      `% inhibition` = Inhibition_pct,
      `In the curve` = ifelse(In_fit, "Yes", "No"),
      Reason
    )
}


sod_plot_calibration <- function(fit, main = "SOD calibration curve") {
  pts <- fit$points |> filter(Type == "Standard", is.finite(Inhibition_pct))
  sign_txt <- ifelse(fit$intercept < 0, "-", "+")
  x_range <- range(c(pts$Inhibition_pct, 50, fit$inhibition_min, fit$inhibition_max), na.rm = TRUE)
  y_range <- range(c(pts$Log10_concentration, fit$log50), na.rm = TRUE)
  p <- ggplot2::ggplot() +
    # working range of % inhibition
    ggplot2::annotate("rect", xmin = fit$inhibition_min, xmax = fit$inhibition_max, ymin = -Inf, ymax = Inf,
                      fill = "#2c7fb8", alpha = 0.06) +
    ggplot2::geom_vline(xintercept = c(fit$inhibition_min, fit$inhibition_max), linetype = 3, colour = "#2c7fb8") +
    ggplot2::geom_abline(intercept = fit$intercept, slope = fit$slope, linewidth = gg_lw(2), colour = "#2c7fb8") +
    ggplot2::geom_vline(xintercept = 50, linetype = 2, colour = "#b00020") +
    ggplot2::geom_hline(yintercept = fit$log50, linetype = 2, colour = "#b00020")
  p <- gg_calibration_points(p, pts, "Inhibition_pct", "Log10_concentration") +
    ggplot2::annotate("point", x = 50, y = fit$log50, shape = 4, size = gg_point(2.2), stroke = 2, colour = "#b00020") +
    gg_corner_text(paste0(
      sprintf("y = %.4f x %s %.4f", fit$slope, sign_txt, abs(fit$intercept)), "\n",
      sprintf("R\u00b2 = %.4f", fit$r2), "\n",
      sprintf("[SOD] at 50 %% inhibition = %.4f U std/mL", fit$sod50)
    )) +
    ggplot2::coord_cartesian(xlim = x_range, ylim = y_range) +
    ggplot2::labs(title = main, x = "% inhibition of NADH oxidation", y = "log10 [SOD]  ([SOD] in U std/mL)") +
    beatox_theme_default() +
    ggplot2::theme(legend.position = "bottom")
  label <- paste0(
    "Well ", pts$Well, " (", pts$SampleID, ")",
    "\nStandard: ", pts$Concentration_U_mL, " U std/mL",
    "\n% inhibition: ", sprintf("%.2f", pts$Inhibition_pct), " %",
    "\n", pts$Reason
  )
  hv <- rbind(
    hover_df(pts$Inhibition_pct, pts$Log10_concentration, label, key = pts$Well),
    hover_df(50, fit$log50, sprintf("[SOD] at 50 %% inhibition = %.4f U std/mL\n= 1 U/mL of SOD activity (unit definition)", fit$sod50))
  )
  beatox_plot(p, hv)
}


## SOD activity of the samples ---------------------------------------------
# Unit (Paoletti et al., 1986; Noury, 2016): 1 U of SOD inhibits
# the rate of NADH oxidation by 50 % under the assay conditions.
#
# For each sample well:
#   1. % inhibition = (corrected slope Blank1 - corrected slope) /
#                     corrected slope Blank1 x 100
#   2. [SOD] = 10^(a x % inhibition + b): concentration of standard
#      giving the same % inhibition (scale of the standards)
#   3. SOD activity in the diluted extract (U/mL)
#        = [SOD] / [SOD]50 x (V standard / V sample)
#      ([SOD]50 = concentration of standard giving 50 % inhibition
#       = 1 U/mL by definition; V standard / V sample = 1 when the
#       same volume of standard and of sample is deposited)
#   4. SOD activity of the pure extract (U/mL)
#        = activity in the diluted extract x dilution factor
#
# Status of each well:
#   "OK"                        : within the calibration range
#   "Outside calibration range" : % inhibition outside the range of
#                                 the standards used (extrapolation)
#   "Invalid: ..."              : % inhibition <= 0 % or >= 100 %
#                                 (no activity is calculated)

sod_calculate_activity_one <- function(
  regression_data,
  fit,
  dilution_table,
  standard_volume_uL = SOD_DEFAULT_STANDARD_VOLUME
) {
  if (!isTRUE(fit$ok)) {
    stop("A valid calibration curve is required.")
  }

  if (!is.finite(fit$sod50) || fit$sod50 <= 0) {
    stop("[SOD] at 50 % inhibition could not be calculated.")
  }

  if (is.null(standard_volume_uL) || is.na(standard_volume_uL) || standard_volume_uL <= 0) {
    stop("The volume of standard solution in the wells must be greater than zero.")
  }

  blanks <- sod_blank_references(regression_data)

  sample_ids <- unique(regression_data$SampleID[sod_is_sample(regression_data$SampleID)])

  if (length(sample_ids) == 0) {
    stop("No sample wells are available.")
  }

  checked <- validate_sample_table(dilution_table, sample_ids)

  replicates <- regression_data |>
    filter(sod_is_sample(SampleID)) |>
    left_join(
      checked |>
        select(
          SampleID,
          Dilution_factor_value = `Dilution factor used`,
          Sample_volume_value = all_of("Sample volume (\u00b5L)")
        ),
      by = "SampleID"
    ) |>
    mutate(
      `Corrected slope` = Slope - blanks$mean_blank2,
      `% inhibition` =
        (blanks$reference - `Corrected slope`) / blanks$reference * 100,
      Status = case_when(
        is.na(`% inhibition`) ~ "Invalid: no slope",
        `% inhibition` <= 0 ~ "Invalid: % inhibition <= 0 %",
        `% inhibition` >= 100 ~ "Invalid: % inhibition >= 100 %",
        `% inhibition` < fit$min_inhibition |
          `% inhibition` > fit$max_inhibition ~ "Outside calibration range",
        TRUE ~ "OK"
      ),
      `[SOD] read on curve (U std/mL)` = ifelse(
        str_detect(Status, "^Invalid"),
        NA_real_,
        10^(fit$slope * `% inhibition` + fit$intercept)
      ),
      "Sample volume (\u00b5L)" = Sample_volume_value,
      `SOD activity - diluted extract (U/mL)` =
        `[SOD] read on curve (U std/mL)` / fit$sod50 *
          standard_volume_uL / Sample_volume_value,
      `Dilution factor` = Dilution_factor_value,
      `SOD activity (U/mL)` =
        `SOD activity - diluted extract (U/mL)` * `Dilution factor`
    ) |>
    select(
      Well,
      SampleID,
      Slope,
      R2,
      N,
      `Corrected slope`,
      `% inhibition`,
      Status,
      `[SOD] read on curve (U std/mL)`,
      all_of("Sample volume (\u00b5L)"),
      `SOD activity - diluted extract (U/mL)`,
      `Dilution factor`,
      `SOD activity (U/mL)`
    ) |>
    arrange(SampleID, well_rank(Well))

  list(
    replicates = replicates,
    info = list(
      mean_blank2 = blanks$mean_blank2,
      reference = blanks$reference,
      n_blank1 = blanks$n_blank1,
      n_blank2 = blanks$n_blank2,
      slope = fit$slope,
      intercept = fit$intercept,
      r2 = fit$r2,
      sod50 = fit$sod50,
      min_conc = fit$min_conc,
      max_conc = fit$max_conc,
      min_inhibition = fit$min_inhibition,
      max_inhibition = fit$max_inhibition,
      standard_volume = standard_volume_uL,
      notes = blanks$notes
    )
  )
}


# Mean results per sample. Wells with an "Invalid" status are never
# used; wells outside the calibration range are used only when
# include_outside = TRUE. 'Wells not used' lists the wells left out
# of the mean and why.
sod_create_mean_results <- function(replicate_results, include_outside = FALSE) {
  replicate_results |>
    mutate(
      .use = (Status == "OK" |
        (isTRUE(include_outside) & Status == "Outside calibration range")) &
        !is.na(`SOD activity (U/mL)`),
      .why = case_when(
        .use ~ NA_character_,
        Status == "Outside calibration range" ~ "outside calibration range",
        TRUE ~ sub("^Invalid: ", "invalid, ", Status)
      )
    ) |>
    group_by(SampleID) |>
    summarise(
      N_wells = n(),
      N_used = sum(.use),
      `Wells not used` = if (all(.use)) "" else paste0(Well[!.use], " (", .why[!.use], ")", collapse = ", "),
      `Mean SOD activity (U/mL)` = ifelse(
        N_used > 0, mean(`SOD activity (U/mL)`[.use]), NA_real_
      ),
      `SD SOD activity (U/mL)` = ifelse(
        N_used > 1, sd(`SOD activity (U/mL)`[.use]), NA_real_
      ),
      .groups = "drop"
    )
}


# Dilution linearity check: the same extract dosed at several
# dilutions (SampleIDs Name_d16, Name_d32 ...) must give the same
# activity of the pure extract. Returns one row per extract dosed
# at more than one dilution.
sod_dilution_check <- function(mean_results, tolerance = SOD_DILUTION_TOLERANCE) {
  df <- mean_results |>
    filter(str_detect(SampleID, SOD_DILUTION_SUFFIX)) |>
    mutate(Extract = sod_base_name(SampleID))

  if (nrow(df) == 0) {
    return(NULL)
  }

  out <- df |>
    group_by(Extract) |>
    filter(n() > 1) |>
    summarise(
      SampleIDs = paste(SampleID, collapse = ", "),
      `SOD activity (U/mL) per dilution` = paste(
        ifelse(is.na(`Mean SOD activity (U/mL)`), "NA", signif(`Mean SOD activity (U/mL)`, 4)),
        collapse = ", "
      ),
      `Difference (%)` = {
        v <- `Mean SOD activity (U/mL)`[!is.na(`Mean SOD activity (U/mL)`)]
        if (length(v) < 2) NA_real_ else (max(v) - min(v)) / mean(v) * 100
      },
      .groups = "drop"
    ) |>
    mutate(
      Consistent = case_when(
        is.na(`Difference (%)`) ~ "Not assessable",
        `Difference (%)` <= tolerance ~ "Yes",
        TRUE ~ "No"
      )
    )

  if (nrow(out) == 0) NULL else out
}


# SOD activity of the samples of one or several plates: each plate is
# corrected with its own Blank1 and Blank2 wells.
#   fit       : one calibration curve (sod_fit_calibration()), or a list
#               of curves named by the number of their plate
#   curve_for : with a list of curves, plate of the curve used by each
#               plate (see curve_assignment())
sod_calculate_activity <- function(regression_data, fit, dilution_table,
                                   standard_volume_uL = SOD_DEFAULT_STANDARD_VOLUME,
                                   curve_for = NULL) {
  if (!is.null(fit$slope) || !is.null(fit$ok)) {
    res <- plate_apply(regression_data, sod_calculate_activity_one,
      fit = fit,
      dilution_table = dilution_table, standard_volume_uL = standard_volume_uL
    )
  } else {
    if (is.null(curve_for)) stop("'curve_for' is needed with several calibration curves.")
    one <- function(d, dilution_table, standard_volume_uL) {
      p <- plate_of(d$Well[1])
      f <- fit[[as.character(curve_for[p])]]
      if (is.null(f)) stop("No calibration curve for this plate.")
      r <- sod_calculate_activity_one(d, f, dilution_table, standard_volume_uL)
      r$info$curve <- paste0("Plate ", curve_for[p])
      r
    }
    res <- plate_apply(regression_data, one,
      dilution_table = dilution_table, standard_volume_uL = standard_volume_uL
    )
  }
  res$replicates <- res$replicates |> arrange(SampleID, well_rank(Well))
  res
}


## Plates with blanks, standards and samples --------------------------------
# Every plate may hold blanks (Blank1, Blank2), standards and samples.
# Each plate with standards gives a calibration curve (its blanks and
# standards); the samples of each plate are calculated with the curve of
# their own plate, or of another plate when they have no standards (see
# the Proteins module).

# Numbers of the plates whose data contain standards.
sod_standard_plates <- function(data) {
  sort(unique(plate_of(data$Well[sod_is_standard(data$SampleID)])))
}

# Blank and standard wells of the plates with standards.
sod_calibration_rows <- function(data) {
  std <- sod_standard_plates(data)
  data[
    plate_of(data$Well) %in% std & !is.na(data$SampleID) & !sod_is_sample(data$SampleID),
    , drop = FALSE
  ]
}

# Blank and sample wells of the plates that contain samples (the
# standards are removed).
sod_sample_rows <- function(data) {
  d <- data[!sod_is_standard(data$SampleID), , drop = FALSE]
  with_samples <- unique(plate_of(d$Well[sod_is_sample(d$SampleID)]))
  d[plate_of(d$Well) %in% with_samples, , drop = FALSE]
}

# Calibration curve of each plate with standards, from the regressions
# of the calibration wells (list named by plate number). Stops with the
# plate in the message when a curve cannot be fitted.
sod_fit_by_plate <- function(cal_regression,
                             inhibition_min = SOD_DEFAULT_INHIBITION_MIN,
                             inhibition_max = SOD_DEFAULT_INHIBITION_MAX) {
  plates <- sod_standard_plates(cal_regression)
  fits <- lapply(plates, function(p) {
    tryCatch(
      sod_fit_calibration(
        cal_regression[plate_of(cal_regression$Well) == p, , drop = FALSE],
        inhibition_min = inhibition_min, inhibition_max = inhibition_max
      ),
      error = function(e) stop(
        curve_title("Calibration curve", p, length(plates)), ": ", conditionMessage(e),
        call. = FALSE
      )
    )
  })
  setNames(fits, as.character(plates))
}

# Parameters of the calibration curve(s): Parameter, Value, Unit for one
# curve; one column per curve otherwise (with the plates that use it).
sod_cal_params_table <- function(fits, curve_for = NULL) {
  rows <- c(
    "Mean Blank2 slope (without mercaptoethanol)",
    "Mean corrected Blank1 slope (100 % oxidation)",
    "Working range of % inhibition (standards)",
    "Slope (a)",
    "Intercept (b)",
    "R\u00b2",
    "Number of standards in the regression",
    "Number of standard wells in the regression",
    "Concentration range of the standards used",
    "% inhibition range of the standards used",
    "log10[SOD] at 50 % inhibition",
    "[SOD] at 50 % inhibition"
  )
  units <- c(
    "a.u./min", "a.u./min", "% inhibition", "1/%", "", "", "standards", "wells",
    "U std/mL", "% inhibition", "", "U std/mL"
  )
  vals <- function(fit) c(
    signif(fit$mean_blank2, 6),
    signif(fit$reference, 6),
    paste0(fit$inhibition_min, " - ", fit$inhibition_max),
    signif(fit$slope, 6),
    signif(fit$intercept, 6),
    round(fit$r2, 4),
    fit$n_standards,
    fit$n_points,
    paste0(fit$min_conc, " - ", fit$max_conc),
    paste0(round(fit$min_inhibition, 2), " - ", round(fit$max_inhibition, 2)),
    signif(fit$log50, 6),
    signif(fit$sod50, 6)
  )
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
sod_cal_points_table <- function(fits) {
  if (length(fits) == 1) return(sod_calibration_wells_table(fits[[1]]))
  bind_rows(lapply(names(fits), function(p) {
    data.frame(Curve = paste0("Plate ", p), sod_calibration_wells_table(fits[[p]]), check.names = FALSE, stringsAsFactors = FALSE)
  }))
}

# Blank references of each samples plate (list, one element per plate).
sod_blank_references_by_plate <- function(regression_data) {
  plates <- sort(unique(plate_of(regression_data$Well)))
  out <- lapply(plates, function(p) {
    tryCatch(
      sod_blank_references(regression_data[plate_of(regression_data$Well) == p, , drop = FALSE]),
      error = function(e) {
        stop(if (length(plates) > 1) paste0("Plate ", p, ": ") else "",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  })
  names(out) <- paste("Plate", plates)
  out
}


# Kinetic of one well with the points of the regression window (see
# plot_kinetic()). The absorbance of NADH is read at 340 nm.
sod_plot_kinetic <- function(data_long, regression, window, well) {
  d <- data_long[data_long$Well == well, , drop = FALSE]
  d <- d[order(d$Time_min), , drop = FALSE]
  r <- if (is.null(regression)) NULL else regression[regression$Well == well, , drop = FALSE]
  has_reg <- !is.null(r) && nrow(r) == 1 && !is.na(r$Slope)
  used <- if (is.null(window)) rep(FALSE, nrow(d)) else d$Time_min %in% window$times
  plot_kinetic(
    d$Time_min, d$Absorbance, used,
    main = paste0(well, " (", d$SampleID[1], ")"),
    slope = if (has_reg) r$Slope else NA_real_,
    r2 = if (has_reg) r$R2 else NA_real_,
    ylab = "Absorbance at 340 nm"
  )
}
