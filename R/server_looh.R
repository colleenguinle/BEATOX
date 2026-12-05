#' Server logic of the LOOH module.
#' @noRd
looh_server <- function(input, output, session, prot_tab_means, example = FALSE, log = NULL) {

  ex <- if (isTRUE(example)) EXAMPLE_SETTINGS$looh else NULL

  # Looh module - reactive storage ===========================================

  # Every plate may hold blanks, standards and samples. Each plate with
  # standards gives a calibration curve (its blanks and standards); the
  # samples of a plate use the curve of their own plate, or, for a plate
  # without standards, the only curve or the curve chosen in tab 03.

  # Plate(s): layouts, validation, status (see utils_plates.R)
  looh_smp <- samples_plates_server(
    input, output, session, "looh_", "plate_smp_table", "validate_plate_smp",
    "plate_smp_status", function(l) looh_validate_plate(l, "plate"), looh_print_plate_status,
    n_default = if (is.null(ex)) 1L else 1L + length(ex$smp_layouts),
    module_key = "LOOH"
  )
  looh_plate_smp_validation <- looh_smp$validation

  # Data of every plate (looh_import_plates())
  looh_imported <- reactiveVal(NULL)
  # Files and layouts used for the import (R code module)
  looh_import_snapshot <- reactiveVal(NULL)

  # Calibration points and removal history of each curve (lists named by
  # the plate of the curve)
  looh_cal_points_all <- reactiveVal(list())
  looh_cal_history_all <- reactiveVal(list())
  # Plate of the curve used by each plate (last calculation)
  looh_curve_used <- reactiveVal(NULL)

  # Curve shown in tab 03 (plate number, as text)
  looh_cal_current <- reactive({
    ids <- names(looh_cal_points_all())
    if (length(ids) == 0) return(NULL)
    sel <- input$looh_cal_curve
    if (!is.null(sel) && sel %in% ids) sel else ids[1]
  })

  # Points and history of the curve shown (read, or write with a value)
  looh_cal_points <- function(value) {
    if (missing(value)) {
      cur <- looh_cal_current()
      if (is.null(cur)) return(NULL)
      return(looh_cal_points_all()[[cur]])
    }
    cur <- isolate(looh_cal_current())
    all <- isolate(looh_cal_points_all())
    all[[cur]] <- value
    looh_cal_points_all(all)
  }

  looh_cal_history <- function(value) {
    if (missing(value)) {
      cur <- looh_cal_current()
      if (is.null(cur)) return(list())
      h <- looh_cal_history_all()[[cur]]
      return(if (is.null(h)) list() else h)
    }
    cur <- isolate(looh_cal_current())
    all <- isolate(looh_cal_history_all())
    all[[cur]] <- value
    looh_cal_history_all(all)
  }

  looh_replicate_data <- reactiveVal(NULL)
  looh_replicate_history <- reactiveVal(list())
  looh_tbh_info <- reactiveVal(NULL)

  looh_final_data <- reactiveVal(NULL)
  looh_final_status <- reactiveVal(NULL)
  looh_final_source <- reactiveVal(NULL)

  looh_reset_final <- function() {
    looh_final_data(NULL)
    looh_final_status(NULL)
    looh_final_source(NULL)
  }

  looh_reset_tbh <- function() {
    looh_replicate_data(NULL)
    looh_replicate_history(list())
    looh_tbh_info(NULL)
    looh_reset_final()
  }

  looh_reset_calibration <- function() {
    looh_cal_points_all(list())
    looh_cal_history_all(list())
    looh_curve_used(NULL)
    looh_reset_tbh()
  }


  ## Sample table: loading volumes and dilution factors ----------------------
  # (filled from the sample plate)

  looh_notify_volume_change <- function() {
    if (!is.null(looh_replicate_data())) {
      looh_reset_tbh()
      showNotification(
        "Loading volumes or dilution factors changed: TBH equivalents must be recalculated (tab 04. TBH Equivalents).",
        type = "warning"
      )
    }
  }

  looh_volume_data <- sample_table_server(
    input,
    output,
    prefix = "looh_",
    ids_reactive = reactive(looh_sample_ids(looh_smp$long())),
    with_volume = TRUE,
    initial = if (!is.null(ex)) example_initial_table(ex$smp_layouts, looh_sample_ids, ex$dilution, ex$volume),
    on_change = looh_notify_volume_change
  )

  observeEvent(
    input$looh_standard_volume,
    {
      looh_notify_volume_change()
    },
    ignoreInit = TRUE
  )

  output$looh_sample_table_preview <- renderTable({
    df <- looh_volume_data()
    validate(need(nrow(df) > 0, "Enter the sample names on the plate(s) (tab 01. Plate Layout) first."))
    check_sample_table(df)
  })
  outputOptions(output, "looh_sample_table_preview", suspendWhenHidden = FALSE)

  output$looh_volume_factor_message <- renderUI({
    df <- looh_volume_data()

    if (nrow(df) == 0) {
      return(NULL)
    }

    std_volume <- input$looh_standard_volume

    if (is.null(std_volume) || is.na(std_volume) || std_volume <= 0) {
      return(
        div(
          class = "warning-text",
          "The volume of standard in the wells must be greater than zero."
        )
      )
    }

    check <- check_sample_table(df)
    volumes <- check[["Sample volume (\u00b5L)"]]
    n_diff <- sum(!is.na(volumes) & volumes != std_volume)

    div(
      if (n_diff > 0) {
        paste0(
          n_diff,
          " sample(s) loaded with a volume different from the ",
          "standards: a volume factor will be applied."
        )
      } else {
        "All samples are loaded with the same volume as the standards (volume factor = 1)."
      }
    )
  })


  ## Import the data files (4 files) -----------------------------------------

  observeEvent(input$looh_import_data, {

    nn <- looh_smp$n()
    before <- samples_file_paths(input, "looh_", "smp_before_file")
    after <- samples_file_paths(input, "looh_", "smp_after_file")
    if (any(vapply(c(before[seq_len(nn)], after[seq_len(nn)]), is.null, logical(1)))) {
      showNotification(
        "Upload the data files before and after Fe(II) for each plate.",
        type = "warning"
      )
      return()
    }

    # Plate layouts read in the files "before Fe(II)" (tab 01 skipped)
    if (layout_from_files(input, "looh_")) {
      ok <- tryCatch(
        {
          looh_smp$from_files(before, "Data file (before Fe(II))")
          TRUE
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 15)
          FALSE
        }
      )
      if (!ok) return()
    }

    if (is.null(looh_plate_smp_validation())) {
      showNotification(
        "Validate the plate layout(s) before importing the data.",
        type = "warning"
      )
      return()
    }

    tryCatch(
      {
        imp <- looh_import_plates(before[seq_len(nn)], after[seq_len(nn)], looh_smp)
        if (length(looh_standard_plates(imp$all_long)) == 0) {
          stop(
            "No plate contains standards (Std...): at least one plate must hold the ",
            "standards and blanks of the calibration curve.",
            call. = FALSE
          )
        }
        looh_imported(imp)
        looh_import_snapshot(list(
          files = list(
            before = samples_file_names(input, "looh_", "smp_before_file", nn),
            after = samples_file_names(input, "looh_", "smp_after_file", nn)
          ),
          layouts = looh_smp$plates()
        ))
        looh_reset_calibration()

        n_negative <- sum(imp$all_long$Delta_Abs < 0, na.rm = TRUE)

        showNotification(
          paste0(
            "Data imported successfully.",
            if (layout_from_files(input, "looh_")) LAYOUT_FROM_FILES_NOTE else "",
            if (n_negative > 0) {
              paste0(
                " Warning: ", n_negative, " well(s) have a negative \u0394Abs ",
                "(after < before): check that the before/after files ",
                "were not swapped."
              )
            } else {
              ""
            }
          ),
          type = if (n_negative > 0) "warning" else "message",
          duration = if (n_negative > 0) 12 else 5
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  output$looh_import_summary <- renderTable({
    req(looh_imported())

    imp <- looh_imported()

    describe_import <- function(x) {
      c(
        x$sheet,
        x$format,
        as.character(x$n_measured),
        as.character(x$n_used)
      )
    }

    data.frame(
      Parameter = c(
        "Sheet",
        "Detected layout",
        "Wells measured in the file",
        "Wells used (assigned in the layout)"
      ),
      setNames(
        as.data.frame(lapply(imp$raw, describe_import), stringsAsFactors = FALSE),
        unname(imp$labels[names(imp$raw)])
      ),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })

  output$looh_well_check <- renderText({
    req(looh_imported())

    imp <- looh_imported()

    describe_wells <- function(x, label) {
      msg <- paste0(label, ": all assigned wells were found in the file.")
      if (length(x$ignored_wells) > 0) {
        msg <- paste0(
          msg,
          " Wells present in the file but not in the layout were ignored (",
          paste(x$ignored_wells, collapse = ", "),
          ")."
        )
      }
      if (nzchar(x$note)) {
        msg <- paste0(msg, " ", x$note)
      }
      msg
    }

    negative <- imp$all_long |>
      filter(!is.na(Delta_Abs), Delta_Abs < 0)

    neg_msg <- if (nrow(negative) > 0) {
      paste0(
        "Warning: negative \u0394Abs (after < before) in well(s) ",
        paste0(negative$Well, " (", negative$SampleID, ")", collapse = ", "),
        ". Check that the before/after files were not swapped."
      )
    } else {
      "\u0394Abs is positive or zero in all wells."
    }

    paste(
      c(
        vapply(
          names(imp$raw),
          function(k) describe_wells(imp$raw[[k]], imp$labels[[k]]),
          character(1)
        ),
        neg_msg
      ),
      collapse = "\n"
    )
  })


  ## Clean data tables and downloads -----------------------------------------

  output$looh_cal_long_table <- renderDT({
    req(looh_imported())
    datatable(
      format_table_sig4(looh_imported()$cal_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$looh_cal_wide_table <- renderDT({
    req(looh_imported())
    datatable(
      format_table_sig4(looh_to_wide_format(looh_imported()$cal_long)),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$looh_smp_long_table <- renderDT({
    req(looh_imported())
    datatable(
      format_table_sig4(looh_imported()$all_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$looh_smp_wide_table <- renderDT({
    req(looh_imported())
    datatable(
      format_table_sig4(looh_to_wide_format(looh_imported()$all_long)),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$looh_download_cal_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_LOOH_calibration_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(looh_imported())
      openxlsx::write.xlsx(round_numeric(looh_imported()$cal_long), file)
    }
  )

  output$looh_download_cal_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_LOOH_calibration_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(looh_imported())
      openxlsx::write.xlsx(round_numeric(looh_to_wide_format(looh_imported()$cal_long)), file)
    }
  )

  output$looh_download_smp_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_LOOH_samples_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(looh_imported())
      openxlsx::write.xlsx(round_numeric(looh_to_wide_format(looh_imported()$all_long)), file)
    }
  )

  output$looh_download_smp_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_LOOH_samples_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(looh_imported())
      openxlsx::write.xlsx(round_numeric(looh_imported()$all_long), file)
    }
  )


  ## Calibration curve -------------------------------------------------------

  looh_fit_or_message <- function(points) {
    tryCatch(
      looh_fit_calibration(points, include_blank = isTRUE(input$looh_include_blank)),
      error = function(e) list(ok = FALSE, message = conditionMessage(e))
    )
  }

  # Curve shown in tab 03
  looh_cal_fit <- reactive({
    req(looh_cal_points())
    looh_fit_or_message(looh_cal_points())
  })

  # Every curve (list named by the plate of the curve)
  looh_cal_fits_all <- reactive({
    lapply(looh_cal_points_all(), looh_fit_or_message)
  })

  observeEvent(input$looh_calculate_calibration, {

    if (is.null(looh_imported())) {
      showNotification("Import the data first.", type = "warning")
      return()
    }

    tryCatch(
      {
        points <- looh_all_calibration_points(looh_imported()$cal_long)

        # Check that every curve can be fitted before storing them.
        for (p in names(points)) {
          tryCatch(
            looh_fit_calibration(points[[p]], include_blank = isTRUE(input$looh_include_blank)),
            error = function(e) stop(
              curve_title("Calibration curve", p, length(points)), ": ", conditionMessage(e),
              call. = FALSE
            )
          )
        }

        looh_cal_points_all(points)
        looh_cal_history_all(setNames(rep(list(list()), length(points)), names(points)))
        looh_reset_tbh()

        showNotification(
          if (length(points) > 1) paste0(length(points), " calibration curves calculated.") else "Calibration curve calculated.",
          type = "message"
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  # Choice of the curve shown, and of the curve of the plates without
  # standards (when several plates have standards)
  output$looh_cal_curve_ui <- renderUI({
    ids <- names(looh_cal_points_all())
    req(length(ids) > 0)
    tagList(
      if (length(ids) > 1) {
        selectInput(
          "looh_cal_curve", "Calibration curve shown",
          choices = setNames(ids, paste("Curve of plate", ids)),
          selected = isolate(looh_cal_current())
        )
      },
      curve_assignment_ui("looh_", looh_imported()$n_plates, as.integer(ids))
    )
  })

  observeEvent(curve_choices(input, "looh_", MAX_SAMPLES_PLATES), {
    if (!is.null(looh_replicate_data())) {
      looh_reset_tbh()
      showNotification(
        "The calibration curve of a plate changed: TBH equivalents must be recalculated.",
        type = "warning"
      )
    }
  }, ignoreInit = TRUE)

  observeEvent(
    input$looh_include_blank,
    {
      if (!is.null(looh_replicate_data())) {
        looh_reset_tbh()
        showNotification(
          "The calibration curve changed: TBH equivalents must be recalculated.",
          type = "warning"
        )
      }
    },
    ignoreInit = TRUE
  )

  output$looh_cal_message <- renderUI({
    fit <- looh_cal_fit()

    if (!isTRUE(fit$ok)) {
      return(div(class = "warning-text", fit$message))
    }

    threshold <- input$looh_r2_threshold

    if (is.null(threshold) || is.na(threshold)) {
      return(NULL)
    }

    if (!r2_ok(fit$r2, threshold)) {
      div(
        class = "warning-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") is below the selected threshold (", threshold, "). ",
          "According to the protocol, a new calibration curve must be prepared."
        )
      )
    } else {
      div(
        class = "success-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") meets the selected threshold (", threshold, ")."
        )
      )
    }
  })

  output$looh_cal_parameters <- renderTable({
    fit <- looh_cal_fit()
    req(isTRUE(fit$ok))

    data.frame(
      Parameter = c(
        "Slope (a)",
        "Intercept (b)",
        "R\u00b2",
        "Number of points in the regression (means)",
        "Mean Blank \u0394Abs (plate of the curve)",
        "Calibration range"
      ),
      Value = c(
        sprintf("%.6f", fit$slope),
        format_sig4(fit$intercept),
        format_sig4(fit$r2),
        as.character(fit$n_points),
        format_sig4(fit$mean_blank),
        paste0(fit$min_conc, " - ", fit$max_conc)
      ),
      Unit = c(
        "a.u./\u00b5M",
        "a.u.",
        "",
        "concentrations",
        "a.u.",
        "\u00b5M of TBH (tubes)"
      ),
      stringsAsFactors = FALSE
    )
  })

  output$looh_cal_plot <- renderPlot({
    fit <- looh_cal_fit()
    req(isTRUE(fit$ok))
    title <- curve_title("TBH calibration curve (LOOH assay)", looh_cal_current(), length(looh_cal_points_all()))
    hover_capture(session, "looh_cal_plot", looh_plot_calibration(fit, main = title))
  })

  hover_tooltip_server(input, output, session, "looh_cal_plot")

  figure_download_server(
    input, output, "looh_cal_plot_dl",
    draw = function() {
      fit <- looh_cal_fit()
      req(isTRUE(fit$ok))
      looh_plot_calibration(
        fit,
        main = curve_title("TBH calibration curve (LOOH assay)", looh_cal_current(), length(looh_cal_points_all()))
      )
    },
    file_stem = function() {
      paste0("BEATOX_LOOH_calibration_curve",
             if (length(looh_cal_points_all()) > 1) paste0("_plate", looh_cal_current()) else "")
    },
    width = 9, height = 6.75
  )

  output$looh_cal_table <- renderDT({
    req(looh_cal_points())
    fit <- looh_cal_fit()

    df <- if (isTRUE(fit$ok)) {
      fit$points |>
        transmute(
          Well,
          SampleID,
          "TBH concentration in the tube (\u00b5M)" = sprintf("%.2f", TBH_tube_uM),
          Abs_before_FeII,
          Abs_after_FeII,
          Delta_Abs,
          "Blank-corrected \u0394Abs" = Corrected_Delta_Abs,
          `In the curve` = ifelse(In_fit, "Yes", "No")
        )
    } else {
      looh_cal_points()
    }

    datatable(
      format_table_sig4(df),
      selection = list(mode = "multiple"),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Remove / undo calibration wells -----------------------------------------

  # Removes calibration wells (button below the table, or right click
  # on a point of the curve).
  looh_remove_cal_wells <- function(wells) {
    current <- looh_cal_points()
    remaining <- current[!current$Well %in% wells, , drop = FALSE]
    if (nrow(remaining) == nrow(current)) {
      return(invisible(NULL))
    }

    valid <- tryCatch(
      {
        looh_fit_calibration(
          remaining,
          include_blank = isTRUE(input$looh_include_blank)
        )
        TRUE
      },
      error = function(e) {
        showNotification(
          paste0("This removal is not possible: ", conditionMessage(e)),
          type = "error",
          duration = 8
        )
        FALSE
      }
    )

    if (!valid) {
      return(invisible(NULL))
    }

    history <- looh_cal_history()
    history[[length(history) + 1L]] <- current
    looh_cal_history(history)

    looh_cal_points(remaining)

    had_results <- !is.null(looh_replicate_data())
    looh_reset_tbh()

    showNotification(
      paste0(
        if (length(wells) == 1) paste0("Well ", wells, " removed") else "Selected wells removed",
        " and calibration curve recalculated. ",
        if (had_results) "TBH equivalents must be recalculated. " else "",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  }

  observeEvent(input$looh_remove_cal_points, {
    req(looh_cal_points())

    selected <- input$looh_cal_table_rows_selected

    if (length(selected) == 0) {
      showNotification("Select at least one calibration well to remove.", type = "warning")
      return()
    }

    # wells of the selected rows of the table (the table shows the
    # wells of the fit when the curve could be fitted)
    fit <- looh_cal_fit()
    shown <- if (isTRUE(fit$ok)) fit$points$Well else looh_cal_points()$Well
    looh_remove_cal_wells(shown[selected])
  })

  plot_well_menu_server(input, output, session, "looh_cal_plot", function(well) {
    req(looh_cal_points())
    looh_remove_cal_wells(well)
  })

  observeEvent(input$looh_undo_cal_points, {
    history <- looh_cal_history()

    if (length(history) == 0) {
      showNotification("There is no calibration removal to undo.", type = "warning")
      return()
    }

    previous <- history[[length(history)]]
    looh_cal_history(history[-length(history)])
    looh_cal_points(previous)

    had_results <- !is.null(looh_replicate_data())
    looh_reset_tbh()

    showNotification(
      paste0(
        "Last calibration removal has been undone. ",
        if (had_results) "TBH equivalents must be recalculated." else ""
      ),
      type = "message"
    )
  })


  ## Tab 04 - TBH equivalents -----------------------------------------------

  observeEvent(input$looh_calculate_tbh, {

    if (is.null(looh_imported())) {
      showNotification("Import the data first.", type = "warning")
      return()
    }

    if (length(looh_cal_points_all()) == 0) {
      showNotification("Calculate the calibration curve first.", type = "warning")
      return()
    }

    fits <- looh_cal_fits_all()
    bad <- names(fits)[!vapply(fits, function(f) isTRUE(f$ok), logical(1))]

    if (length(bad) > 0) {
      showNotification(
        paste0(curve_title("Calibration curve", bad[1], length(fits)), ": ", fits[[bad[1]]]$message),
        type = "error", duration = 10
      )
      return()
    }

    tryCatch(
      {
        n_plates <- looh_imported()$n_plates
        assignment <- curve_assignment(
          n_plates, as.integer(names(fits)), curve_choices(input, "looh_", n_plates)
        )
        result <- looh_calculate_tbh(
          sample_long = looh_imported()$smp_long,
          fit = fits,
          sample_table = looh_volume_data(),
          standard_volume = input$looh_standard_volume,
          curve_for = assignment
        )
        looh_curve_used(assignment)

        looh_replicate_data(result$replicates)
        looh_replicate_history(list())
        looh_tbh_info(result$info)
        looh_reset_final()

        n_out <- sum(result$replicates$Status != "OK")

        showNotification(
          paste0(
            "TBH equivalents calculated successfully.",
            if (n_out > 0) {
              paste0(" ", n_out, " well(s) are outside the calibration range (see the message below).")
            } else {
              ""
            }
          ),
          type = if (n_out > 0) "warning" else "message",
          duration = if (n_out > 0) 10 else 5
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  output$looh_tbh_info_text <- renderPrint({
    req(looh_tbh_info())
    info <- looh_tbh_info()

    cat("Calibration curve:\n")
    if (length(looh_cal_points_all()) > 1) {
      cat("  Curve used:", plate_value_text(info$curve), "\n")
    }
    cat("  Slope (a):", plate_value_text(info$slope, function(v) sprintf("%.6f", v)), "a.u./\u00b5M\n")
    cat("  Intercept (b):", plate_value_text(info$intercept, format_sig4), "a.u.\n")
    cat("  R\u00b2:", plate_value_text(info$r2, format_sig4), "\n")
    cat("  Calibration range (\u00b5M of TBH, tubes):", plate_value_text(info$min_conc), "-",
        plate_value_text(info$max_conc), "\n")
    cat("Samples:\n")
    cat("  Mean Blank \u0394Abs:", plate_value_text(info$mean_blank, format_sig4), "a.u.\n")
    cat("  Blank source:", plate_value_text(info$blank_source))
  })

  output$looh_range_warning <- renderUI({
    req(looh_replicate_data())
    range_warning_ui(looh_replicate_data())
  })

  looh_mean_results <- reactive({
    req(looh_replicate_data())
    looh_create_mean_results(looh_replicate_data(), isTRUE(input$looh_include_outside))
  })

  observeEvent(input$looh_include_outside, {
    looh_reset_final()
  }, ignoreInit = TRUE)

  output$looh_replicate_table <- renderDT({
    req(looh_replicate_data())

    # Mean_Blank_Delta_Abs is kept in the stored data (export) but is
    # already displayed once in the info box above.
    df <- looh_replicate_data() |>
      select(-Mean_Blank_Delta_Abs) |>
      flag_negative("TBH equivalents (\u00b5M)")

    datatable(
      format_table_sig4(df),
      selection = list(mode = "multiple"),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    ) |>
      style_status() |>
      style_negative(df)
  })

  output$looh_negative_warning <- renderUI({
    req(looh_replicate_data())
    negative_values_ui(looh_replicate_data(), "TBH equivalents (\u00b5M)", "TBH equivalent (LOOH)")
  })

  output$looh_mean_table <- renderDT({
    req(looh_mean_results())

    datatable(
      format_table_sig4(looh_mean_results()),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Remove / undo technical replicates --------------------------------------

  observeEvent(input$looh_remove_replicates, {
    req(looh_replicate_data())

    selected <- input$looh_replicate_table_rows_selected

    if (length(selected) == 0) {
      showNotification("Select at least one technical replicate row to remove.", type = "warning")
      return()
    }

    current <- looh_replicate_data()
    remaining <- current[-selected, , drop = FALSE]

    if (nrow(remaining) == 0) {
      showNotification("At least one technical replicate must remain.", type = "error")
      return()
    }

    history <- looh_replicate_history()
    history[[length(history) + 1L]] <- current
    looh_replicate_history(history)

    looh_replicate_data(remaining)

    had_final <- !is.null(looh_final_data())
    looh_reset_final()

    showNotification(
      paste0(
        "Selected technical replicates removed and mean results recalculated. ",
        if (had_final) "LOOH concentrations (tab 05. LOOH Concentration) must be recalculated. " else "",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  })

  observeEvent(input$looh_undo_replicates, {
    history <- looh_replicate_history()

    if (length(history) == 0) {
      showNotification("There is no technical replicate removal to undo.", type = "warning")
      return()
    }

    previous <- history[[length(history)]]
    looh_replicate_history(history[-length(history)])
    looh_replicate_data(previous)

    had_final <- !is.null(looh_final_data())
    looh_reset_final()

    showNotification(
      paste0(
        "Last technical replicate removal has been undone and mean results recalculated.",
        if (had_final) " LOOH concentrations (tab 05. LOOH Concentration) must be recalculated." else ""
      ),
      type = "message"
    )
  })


  ## Tab 05 - LOOH concentration normalized to proteins ---------------------

  looh_protein_source <- protein_source_server(input, output, "looh_", prot_tab_means)

  observeEvent(input$looh_calculate_final, {

    if (is.null(looh_replicate_data())) {
      looh_final_status(
        list(type = "warning", text = "Calculate the TBH equivalents first (tab 04. TBH Equivalents).")
      )
      looh_final_data(NULL)
      return()
    }

    source <- looh_protein_source()

    if (!isTRUE(source$ok)) {
      looh_final_status(list(type = "warning", text = source$message))
      looh_final_data(NULL)
      return()
    }

    attached <- looh_normalise_to_proteins(looh_mean_results(), source)

    looh_final_data(attached$data)
    looh_final_source(source$label)
    looh_final_status(protein_status_message(attached, source, "LOOH concentrations"))
  })

  output$looh_final_message <- renderUI({
    status <- looh_final_status()
    req(status)
    div(
      class = if (status$type == "success") "success-text" else "warning-text",
      status$text
    )
  })

  output$looh_final_table <- renderDT({
    req(looh_final_data())

    # µmol TBH/mg values are very small: shown in scientific notation.
    df <- format_table_sig4(looh_final_data())
    df[["LOOH (\u00b5mol TBH/mg proteins)"]] <- ifelse(
      is.na(looh_final_data()[["LOOH (\u00b5mol TBH/mg proteins)"]]),
      NA_character_,
      formatC(looh_final_data()[["LOOH (\u00b5mol TBH/mg proteins)"]], format = "e", digits = 4)
    )

    datatable(
      df,
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Tab 06 - Excel export --------------------------------------------------

  output$looh_download_results <- downloadHandler(

    filename = function() {
      paste0("BEATOX_LOOH_", Sys.Date(), ".xlsx")
    },

    content = function(file) {

      req(input$looh_export_sheets)

      wb <- createWorkbook()
      skipped <- character(0)
      sel <- input$looh_export_sheets

      add_sheet <- function(name, df) {
        addWorksheet(wb, name)
        writeData(wb, name, df)
      }

      if ("plate_smp" %in% sel) {
        add_plate_sheets(add_sheet, looh_smp$plates(), label = "Plate Layout")
      }

      if ("volumes" %in% sel) {
        if (nrow(looh_volume_data()) == 0) {
          skipped <- c(skipped, "Sample Table")
        } else {
          std_volume <- input$looh_standard_volume
          add_sheet(
            "Sample Table",
            check_sample_table(looh_volume_data()) |>
              mutate(
                "Standard volume (\u00b5L)" = std_volume,
                `Volume factor` = std_volume / .data[["Sample volume (\u00b5L)"]]
              ) |>
              round_numeric()
          )
        }
      }

      if ("clean_cal" %in% sel) {
        if (is.null(looh_imported())) {
          skipped <- c(skipped, "Clean Data - Calibration")
        } else {
          add_sheet("Clean Data - Calibration", round_numeric(looh_imported()$cal_long))
        }
      }

      if ("clean_smp" %in% sel) {
        if (is.null(looh_imported())) {
          skipped <- c(skipped, "Clean Data - All Wells")
        } else {
          add_sheet("Clean Data - All Wells", round_numeric(looh_imported()$all_long))
        }
      }

      fits <- looh_cal_fits_all()
      fit_ok <- length(fits) > 0 && all(vapply(fits, function(f) isTRUE(f$ok), logical(1)))

      if ("cal_params" %in% sel) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Curve")
        } else {
          add_sheet("Calibration Curve", looh_cal_params_table(fits, looh_curve_used()))
        }
      }

      if ("cal_points" %in% sel) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Wells")
        } else {
          add_sheet("Calibration Wells", round_numeric(looh_cal_points_table(fits)))
        }
      }

      if ("replicate" %in% sel) {
        if (is.null(looh_replicate_data())) {
          skipped <- c(skipped, "Technical Replicates")
        } else {
          add_sheet("Technical Replicates", round_numeric(looh_replicate_data()))
        }
      }

      if ("mean" %in% sel) {
        if (is.null(looh_replicate_data())) {
          skipped <- c(skipped, "Mean Results")
        } else {
          add_sheet(
            "Mean Results",
            round_numeric(looh_mean_results())
          )
        }
      }

      if ("final" %in% sel) {
        if (is.null(looh_final_data())) {
          skipped <- c(skipped, "LOOH Concentrations")
        } else {
          # µmol TBH/mg values are very small: kept with 4 significant
          # digits instead of 4 decimals.
          final <- looh_final_data()
          umol <- final[["LOOH (\u00b5mol TBH/mg proteins)"]]
          final <- round_numeric(final)
          final[["LOOH (\u00b5mol TBH/mg proteins)"]] <- signif(umol, 4)
          add_sheet("LOOH Concentrations", final)
        }
      }

      if ("parameters" %in% sel) {
        add_sheet(
          "Analysis Parameters",
          flag_defaults(data.frame(
            Parameter = c(
              "Method",
              "R\u00b2 threshold",
              "R\u00b2 acceptance rule",
              "Blank wells included in the regression (0 \u00b5M point)",
              "Calibration x-axis",
              "Volume of standard in the wells (\u00b5L)",
              "a.u."
            ),
            Value = c(
              paste0(
                "FOX assay (Arab and Steghens, 2004 - https://doi.org/", REF_DOI[["arab"]],
                "), 620 nm, \u0394Abs = after Fe(II) - before Fe(II)"
              ),
              as.character(input$looh_r2_threshold),
              "R\u00b2 >= threshold",
              ifelse(isTRUE(input$looh_include_blank), "Yes", "No"),
              "TBH concentration in the tubes (\u00b5M); regression on the individual wells",
              as.character(input$looh_standard_volume),
              AU_NOTE
            ),
            stringsAsFactors = FALSE
          ), list("R\u00b2 threshold" = LOOH_DEFAULT_R2_THRESHOLD, "Blank wells included in the regression (0 \u00b5M point)" = "Yes", "Volume of standard in the wells (\u00b5L)" = LOOH_DEFAULT_LOADING_VOLUME))
        )
      }

      # Figure of the calibration curve (image), added after the column
      # widths: to the right of the table of the sheet "Calibration
      # Wells" (or "Calibration Curve"), otherwise on its own sheet
      want_figure <- "cal_figure" %in% sel
      if (want_figure && !fit_ok) {
        skipped <- c(skipped, "Calibration Curve (figure)")
      }
      figure_ok <- want_figure && fit_ok

      if (length(skipped) > 0 || (length(names(wb)) == 0 && !figure_ok)) {
        add_sheet(
          "Notes",
          data.frame(
            Note = if (length(skipped) > 0) {
              paste0(
                "Sheet not exported because the corresponding ",
                "analysis step has not been completed: ",
                skipped
              )
            } else {
              "No sheet selected."
            },
            stringsAsFactors = FALSE
          )
        )
      }

      for (sheet_name in names(wb)) {
        setColWidths(wb, sheet = sheet_name, cols = 1:20, widths = "auto")
      }

      if (figure_ok) {
        draws <- lapply(names(fits), function(p) {
          force(p)
          function() looh_plot_calibration(
            fits[[p]], main = curve_title("TBH calibration curve (LOOH assay)", p, length(fits))
          )
        })
        add_calibration_figure(wb, draws, placements = list(
          "Calibration Wells" = ncol(looh_cal_points_table(fits)),
          "Calibration Curve" = ncol(looh_cal_params_table(fits))
        ))
      }

      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  # Example mode: layouts, sample table and files already loaded (plate 1:
  # standards of the calibration curve; plates 2-4: samples)
  if (!is.null(ex)) isolate({
    ex_before <- c(ex$cal_before, ex$smp_before)
    ex_after <- c(ex$cal_after, ex$smp_after)
    looh_smp$set_plates(lapply(c(ex$cal_layout, ex$smp_layouts), example_layout))
    looh_smp$validate()
    looh_imported(looh_import_plates(
      lapply(ex_before, beatox_example_file), lapply(ex_after, beatox_example_file), looh_smp
    ))
    looh_import_snapshot(list(
      files = list(before = ex_before, after = ex_after),
      layouts = looh_smp$plates()
    ))
  })

  # Settings of the current results, for the R code module
  log_register(log, "looh", function() {
    reps <- looh_replicate_data()
    snap <- looh_import_snapshot()
    info <- looh_tbh_info()
    if (is.null(reps) || is.null(snap) || is.null(info)) return(NULL)
    c(snap, list(
      sample_table = looh_volume_data(),
      standard_volume = info$standard_volume,
      include_blank = isTRUE(input$looh_include_blank),
      # curve of each plate: only needed with several curves
      curve_for = if (length(looh_cal_points_all()) > 1) looh_curve_used() else NULL,
      removed_calibration_wells = unlist(lapply(names(looh_cal_points_all()), function(p) {
        removed_from_history(looh_cal_history_all()[[p]], looh_cal_points_all()[[p]])
      })),
      removed_wells = removed_from_history(looh_replicate_history(), reps),
      include_outside = isTRUE(input$looh_include_outside),
      proteins = protein_source_state(input, "looh_", !is.null(looh_final_data()))
    ))
  })
}
