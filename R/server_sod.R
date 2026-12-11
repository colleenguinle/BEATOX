#' Server logic of the SOD activity module.
#' @noRd
sod_server <- function(input, output, session, prot_tab_means, example = FALSE, log = NULL) {

  ex <- if (isTRUE(example)) EXAMPLE_SETTINGS$sod else NULL

  # SOD activity module - reactive storage ===================================

  # Every plate may hold blanks (Blank1, Blank2), standards and samples.
  # Each plate with standards gives a calibration curve (its blanks and
  # standards); the samples of a plate use the curve of their own plate,
  # or, for a plate without standards, the only curve or the curve chosen
  # in tab 03.

  # Plate(s): layouts, validation, status (see utils_plates.R)
  sod_smp <- samples_plates_server(
    input, output, session, "sod_", "plate_smp_table", "validate_plate_smp",
    "plate_smp_status", function(l) sod_validate_plate(l, "plate"), sod_print_plate_status,
    n_default = if (is.null(ex)) 1L else 1L + length(ex$smp_layouts),
    module_key = "SOD"
  )
  sod_plate_smp_validation <- sod_smp$validation

  # Data of every plate (all wells, "P<plate>-<well>" with several plates)
  sod_imported_smp <- reactiveVal(NULL)
  # Files and layouts used for the import (R code module)
  sod_import_snapshot <- reactiveVal(NULL)

  # Blank and standard wells of the plates with standards (tab 03)
  sod_imported_cal <- reactive({
    imp <- sod_imported_smp()
    if (is.null(imp)) return(NULL)
    subset_import(imp, sod_calibration_rows(imp$data_long))
  })

  # Blank and sample wells of the plates with samples (tab 04)
  sod_imported_samples <- reactive({
    imp <- sod_imported_smp()
    if (is.null(imp)) return(NULL)
    subset_import(imp, sod_sample_rows(imp$data_long))
  })

  # Plate of the curve used by each plate (last calculation)
  sod_curve_used <- reactiveVal(NULL)

  sod_cal_reg <- reactiveVal(NULL)
  sod_cal_reg_history <- reactiveVal(list())
  sod_cal_window_used <- reactiveVal(NULL)

  sod_smp_reg <- reactiveVal(NULL)
  sod_smp_reg_history <- reactiveVal(list())
  sod_smp_window_used <- reactiveVal(NULL)

  sod_replicate_data <- reactiveVal(NULL)
  sod_replicate_history <- reactiveVal(list())
  sod_activity_info <- reactiveVal(NULL)

  sod_specific_data <- reactiveVal(NULL)
  sod_specific_status <- reactiveVal(NULL)
  sod_specific_source <- reactiveVal(NULL)

  sod_reset_specific <- function() {
    sod_specific_data(NULL)
    sod_specific_status(NULL)
    sod_specific_source(NULL)
  }

  sod_reset_activity <- function() {
    sod_replicate_data(NULL)
    sod_replicate_history(list())
    sod_activity_info(NULL)
    sod_reset_specific()
  }

  sod_reset_cal_regression <- function() {
    sod_curve_used(NULL)
    sod_cal_reg(NULL)
    sod_cal_reg_history(list())
    sod_cal_window_used(NULL)
    sod_reset_activity()
  }

  sod_reset_smp_regression <- function() {
    sod_smp_reg(NULL)
    sod_smp_reg_history(list())
    sod_smp_window_used(NULL)
    sod_reset_activity()
  }


  ## Sample table: dilution factors and sample volumes -----------------------
  # (filled from the sample plate)

  sod_dilution_data <- sample_table_server(
    input,
    output,
    prefix = "sod_",
    ids_reactive = reactive(sod_sample_ids(sod_smp$long())),
    with_volume = TRUE,
    initial = if (!is.null(ex)) example_initial_table(ex$smp_layouts, sod_sample_ids, ex$dilution, ex$volume),
    on_change = function() {
      if (!is.null(sod_replicate_data())) {
        sod_reset_activity()
        showNotification(
          "Dilution factors or sample volumes changed: SOD activities must be recalculated (tab 04. Enzyme Activity).",
          type = "warning"
        )
      }
    }
  )

  output$sod_sample_table_preview <- renderTable({
    df <- sod_dilution_data()
    validate(need(nrow(df) > 0, "Enter the sample names on the plate(s) (tab 01. Plate Layout) first."))
    check_sample_table(df)
  })
  outputOptions(output, "sod_sample_table_preview", suspendWhenHidden = FALSE)


  ## Import the data files ---------------------------------------------------

  observeEvent(input$sod_import_data, {

    files <- samples_file_paths(input, "sod_", "samples_file")

    if (any(vapply(files[seq_len(sod_smp$n())], is.null, logical(1)))) {
      showNotification("Upload one data file per plate.", type = "warning")
      return()
    }

    # Plate layouts read in the data files (tab 01 skipped)
    if (layout_from_files(input, "sod_")) {
      ok <- tryCatch(
        {
          sod_smp$from_files(files, "Data file")
          TRUE
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 15)
          FALSE
        }
      )
      if (!ok) return()
    }

    if (is.null(sod_plate_smp_validation())) {
      showNotification(
        "Validate the plate layout(s) before importing the data.",
        type = "warning"
      )
      return()
    }

    tryCatch(
      {
        imp <- import_samples_plates(
          sod_smp, files,
          function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
          label = "Data file"
        )
        if (length(sod_standard_plates(imp$data_long)) == 0) {
          stop(
            "No plate contains standards (Std...): at least one plate must hold the ",
            "standards and blanks of the calibration curve.",
            call. = FALSE
          )
        }

        sod_imported_smp(imp)
        sod_import_snapshot(list(
          files = list(plates = samples_file_names(input, "sod_", "samples_file", sod_smp$n())),
          layouts = sod_smp$plates()
        ))
        sod_reset_cal_regression()
        sod_reset_smp_regression()

        showNotification(
          paste0(
            "Data imported successfully.",
            if (layout_from_files(input, "sod_")) LAYOUT_FROM_FILES_NOTE else ""
          ),
          type = "message",
          duration = if (layout_from_files(input, "sod_")) 10 else 5
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  output$sod_import_summary <- renderTable({
    req(sod_imported_smp())

    smp <- sod_imported_smp()
    std <- sod_standard_plates(smp$data_long)

    info <- function(x) c(
      x$sheet,
      as.character(x$header_row),
      as.character(length(x$measured_wells)),
      as.character(length(unique(x$data_long$Time_min)))
    )
    out <- data.frame(
      Parameter = c(
        "Sheet",
        "Detected header row",
        "Wells used (assigned in the layout)",
        "Number of kinetic time points",
        "Standards (calibration curve)"
      ),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    labels <- plate_labels(smp$n_plates, "Plate")
    for (k in seq_along(smp$per_plate)) {
      out[[labels[k]]] <- c(info(smp$per_plate[[k]]), if (k %in% std) "Yes" else "No")
    }
    out
  })

  output$sod_well_check <- renderText({
    req(sod_imported_smp())

    describe <- function(x, label) {
      msg <- paste0(label, ": all assigned wells were found in the file.")
      if (length(x$ignored_wells) > 0) {
        msg <- paste0(
          msg,
          " Wells present in the file but not in the layout were ignored (",
          paste(x$ignored_wells, collapse = ", "), ")."
        )
      }
      msg
    }

    paste(vapply(seq_along(sod_imported_smp()$per_plate), function(k) {
      describe(sod_imported_smp()$per_plate[[k]], plate_labels(sod_imported_smp()$n_plates, "Plate")[k])
    }, character(1)), collapse = "\n")
  })


  ## Common regression window ------------------------------------------------

  sod_make_window <- function(imported) {
    tryCatch(
      sod_select_window(
        imported$data_long$Time_min,
        input$sod_window_start,
        input$sod_window_end
      ),
      error = function(e) list(ok = FALSE, message = conditionMessage(e))
    )
  }

  sod_window_cal <- reactive({
    req(sod_imported_cal())
    sod_make_window(sod_imported_cal())
  })

  sod_window_smp <- reactive({
    req(sod_imported_samples())
    sod_make_window(sod_imported_samples())
  })

  # The window is shown in tab 03 (sod_window_start / _end) and in tab 04
  # (sod_window_start_smp / _end_smp): the two pairs of inputs are kept
  # identical; the calculations use sod_window_start / _end.
  sod_window_sync <- function(from, to) {
    observeEvent(input[[from]], {
      if (!identical(input[[from]], input[[to]])) {
        updateNumericInput(session, to, value = input[[from]])
      }
    }, ignoreInit = TRUE)
  }
  sod_window_sync("sod_window_start", "sod_window_start_smp")
  sod_window_sync("sod_window_start_smp", "sod_window_start")
  sod_window_sync("sod_window_end", "sod_window_end_smp")
  sod_window_sync("sod_window_end_smp", "sod_window_end")

  # Note shown below the window when it is shorter than recommended
  sod_short_window_note <- function(w) {
    if (isTRUE(w$ok) && (w$end - w$start) < SOD_RECOMMENDED_WINDOW_MIN) {
      paste0(
        "\nNote: the window is shorter than ", SOD_RECOMMENDED_WINDOW_MIN,
        " min (a window of at least ", SOD_RECOMMENDED_WINDOW_MIN, " min is recommended; Noury, 2016)."
      )
    } else {
      ""
    }
  }

  observeEvent(
    list(input$sod_window_start, input$sod_window_end),
    {
      if (!is.null(sod_cal_reg()) || !is.null(sod_smp_reg())) {
        sod_reset_cal_regression()
        sod_reset_smp_regression()
        showNotification(
          "The regression window changed: run the linear regressions again (tabs 03 and 04).",
          type = "warning"
        )
      }
    },
    ignoreInit = TRUE
  )


  ## Clean data tables and downloads -----------------------------------------

  output$sod_cal_long_table <- renderDT({
    req(sod_imported_cal())
    datatable(
      format_table_sig4(sod_imported_cal()$data_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$sod_cal_wide_table <- renderDT({
    req(sod_imported_cal())
    datatable(
      format_table_sig4(sod_imported_cal()$data_wide),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$sod_smp_long_table <- renderDT({
    req(sod_imported_smp())
    datatable(
      format_table_sig4(sod_imported_smp()$data_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$sod_smp_wide_table <- renderDT({
    req(sod_imported_smp())
    datatable(
      format_table_sig4(sod_imported_smp()$data_wide),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$sod_download_cal_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_SOD_calibration_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(sod_imported_cal())
      openxlsx::write.xlsx(round_numeric(sod_imported_cal()$data_long), file)
    }
  )

  output$sod_download_cal_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_SOD_calibration_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(sod_imported_cal())
      openxlsx::write.xlsx(round_numeric(sod_imported_cal()$data_wide), file)
    }
  )

  output$sod_download_smp_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_SOD_samples_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(sod_imported_smp())
      openxlsx::write.xlsx(round_numeric(sod_imported_smp()$data_wide), file)
    }
  )

  output$sod_download_smp_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_SOD_samples_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(sod_imported_smp())
      openxlsx::write.xlsx(round_numeric(sod_imported_smp()$data_long), file)
    }
  )


  ## Shared display of the well regressions (R² flags) -----------------------

  sod_r2_warning_ui <- function(df) {
    n_bad <- sum(!df$R2_OK)
    if (n_bad == 0) {
      div(class = "success-text", "All individual well regressions meet the selected R\u00b2 threshold.")
    } else {
      div(
        class = "warning-text",
        p(paste0(
          n_bad,
          " well(s) have an R\u00b2 below the selected threshold (highlighted ",
          "in red in the table below, R2_OK = No). They have not been ",
          "automatically excluded:"
        )),
        p(r2_flagged_text(df))
      )
    }
  }


  ## Tab 03 - linear regression of the calibration wells --------------------

  output$sod_cal_window_text <- renderText({
    if (is.null(sod_imported_cal())) {
      return("Import the data first (tab 02. Data Import).")
    }
    paste0(
      sod_describe_window(sod_window_cal(), "Regression window"),
      sod_short_window_note(sod_window_cal())
    )
  })

  observeEvent(input$sod_run_cal_regression, {

    if (is.null(sod_imported_cal())) {
      showNotification("Import the data first (tab 02. Data Import).", type = "warning")
      return()
    }

    window <- sod_window_cal()

    if (!isTRUE(window$ok)) {
      showNotification(window$message, type = "error", duration = 8)
      return()
    }

    tryCatch(
      {
        reg <- sod_calculate_regression(sod_imported_cal()$data_long, window)

        sod_cal_reg(reg)
        sod_cal_reg_history(list())
        sod_cal_window_used(window)

        had_results <- !is.null(sod_replicate_data())
        sod_reset_activity()

        showNotification(
          paste0(
            "Linear regression of the calibration wells completed. ",
            if (had_results) "SOD activities must be recalculated (tab 04. Enzyme Activity)." else ""
          ),
          type = "message"
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  sod_cal_reg_display <- reactive({
    req(sod_cal_reg())
    sod_cal_reg() |>
      sod_flag_r2(input$sod_cal_well_r2) |>
      select(Well, SampleID, Slope, R2, R2_OK, N)
  })

  output$sod_cal_regression_table <- renderDT({
    r2_datatable(sod_cal_reg_display())
  })

  output$sod_cal_r2_warning <- renderUI({
    sod_r2_warning_ui(sod_cal_reg_display())
  })

  kinetic_view_server(
    input, output, session, "sod_", "cal_kinetic",
    choices = reactive(kinetic_well_choices(sod_imported_cal()$data_long)),
    table_id = "sod_cal_regression_table",
    rows = reactive(sod_cal_reg_display()$Well),
    draw = function(well) sod_plot_kinetic(sod_imported_cal()$data_long, sod_cal_reg(), sod_cal_window_used(), well)
  )


  ## Tab 03 - calibration curve ---------------------------------------------

  # Every curve (list named by the plate of the curve)
  sod_cal_fits_all <- reactive({
    req(sod_cal_reg())
    reg <- sod_cal_reg()
    plates <- sod_standard_plates(reg)
    setNames(lapply(plates, function(p) {
      tryCatch(
        sod_fit_calibration(
          reg[plate_of(reg$Well) == p, , drop = FALSE],
          inhibition_min = input$sod_inhibition_min,
          inhibition_max = input$sod_inhibition_max
        ),
        error = function(e) list(ok = FALSE, message = conditionMessage(e))
      )
    }), as.character(plates))
  })

  # Curve shown in tab 03 (plate number, as text)
  sod_cal_current <- reactive({
    ids <- names(sod_cal_fits_all())
    req(length(ids) > 0)
    sel <- input$sod_cal_curve
    if (!is.null(sel) && sel %in% ids) sel else ids[1]
  })

  sod_cal_fit <- reactive({
    sod_cal_fits_all()[[sod_cal_current()]]
  })

  # Choice of the curve shown, and of the curve of the plates without
  # standards (when several plates have standards)
  output$sod_cal_curve_ui <- renderUI({
    ids <- names(sod_cal_fits_all())
    req(length(ids) > 0)
    tagList(
      if (length(ids) > 1) {
        selectInput(
          "sod_cal_curve", "Calibration curve shown",
          choices = setNames(ids, paste("Curve of plate", ids)),
          selected = isolate(sod_cal_current())
        )
      },
      curve_assignment_ui("sod_", sod_imported_smp()$n_plates, as.integer(ids))
    )
  })

  observeEvent(curve_choices(input, "sod_", MAX_SAMPLES_PLATES), {
    if (!is.null(sod_replicate_data())) {
      sod_reset_activity()
      showNotification(
        "The calibration curve of a plate changed: SOD activities must be recalculated (tab 04. Enzyme Activity).",
        type = "warning"
      )
    }
  }, ignoreInit = TRUE)

  # The working range changes the calibration curve: the SOD
  # activities must then be recalculated.
  observeEvent(
    list(input$sod_inhibition_min, input$sod_inhibition_max),
    {
      if (!is.null(sod_replicate_data())) {
        sod_reset_activity()
        showNotification(
          "The working range of % inhibition changed: SOD activities must be recalculated (tab 04. Enzyme Activity).",
          type = "warning"
        )
      }
    },
    ignoreInit = TRUE
  )

  output$sod_cal_blank_text <- renderPrint({
    fit <- sod_cal_fit()

    if (!isTRUE(fit$ok)) {
      cat(fit$message)
      return(invisible(NULL))
    }

    cat("Mean Blank2 slope (without mercaptoethanol):", format_sig4(fit$mean_blank2), "a.u./min\n")
    cat("  -> subtracted from every slope of the calibration plate.\n")
    cat("Mean corrected Blank1 slope (with mercaptoethanol):", format_sig4(fit$reference), "a.u./min\n")
    cat("  -> 100% NADH oxidation = 0% inhibition reference.\n")
    cat("a.u. = arbitrary units (absorbance is dimensionless).\n")
  })

  output$sod_cal_message <- renderUI({
    fit <- sod_cal_fit()

    if (!isTRUE(fit$ok)) {
      return(div(class = "warning-text", fit$message))
    }

    r2_msg <- if (!r2_ok(fit$r2, input$sod_curve_r2)) {
      div(
        class = "warning-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") is below the selected threshold (", input$sod_curve_r2, ")."
        )
      )
    } else {
      div(
        class = "success-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") meets the selected threshold (", input$sod_curve_r2, ")."
        )
      )
    }

    tagList(
      r2_msg,
      lapply(fit$notes, function(n) div(class = "warning-text", paste("Note:", n)))
    )
  })

  output$sod_cal_parameters <- renderTable({
    fit <- sod_cal_fit()
    req(isTRUE(fit$ok))

    data.frame(
      Parameter = c(
        "Slope (a)",
        "Intercept (b)",
        "R\u00b2",
        "Number of standards in the regression",
        "Number of standard wells in the regression",
        "Concentration range of the standards used",
        "% inhibition range of the standards used (calibration range)"
      ),
      Value = c(
        format_sig4(fit$slope),
        format_sig4(fit$intercept),
        format_sig4(fit$r2),
        as.character(fit$n_standards),
        as.character(fit$n_points),
        paste0(fit$min_conc, " - ", fit$max_conc),
        paste0(sprintf("%.2f", fit$min_inhibition), " - ", sprintf("%.2f", fit$max_inhibition))
      ),
      Unit = c(
        "1/%",
        "",
        "",
        "standards",
        "wells",
        "U std/mL",
        "% inhibition"
      ),
      stringsAsFactors = FALSE
    )
  })

  output$sod_cal_sod50 <- renderTable({
    fit <- sod_cal_fit()
    req(isTRUE(fit$ok))

    data.frame(
      Parameter = c(
        "log10[SOD] at 50% inhibition = a \u00d7 50 + b",
        "[SOD] at 50% inhibition = 10^(a \u00d7 50 + b)"
      ),
      Value = c(format_sig4(fit$log50), format_sig4(fit$sod50)),
      Unit = c(
        "",
        "U std/mL"
      ),
      stringsAsFactors = FALSE
    )
  })

  output$sod_cal_plot <- renderPlot({
    fit <- sod_cal_fit()
    req(isTRUE(fit$ok))
    title <- curve_title("SOD calibration curve", sod_cal_current(), length(sod_cal_fits_all()))
    hover_capture(session, "sod_cal_plot", sod_plot_calibration(fit, main = title))
  })

  hover_tooltip_server(input, output, session, "sod_cal_plot")

  figure_download_server(
    input, output, "sod_cal_plot_dl",
    draw = function() {
      fit <- sod_cal_fit()
      req(isTRUE(fit$ok))
      sod_plot_calibration(
        fit,
        main = curve_title("SOD calibration curve", sod_cal_current(), length(sod_cal_fits_all()))
      )
    },
    file_stem = function() {
      paste0("BEATOX_SOD_calibration_curve",
             if (length(sod_cal_fits_all()) > 1) paste0("_plate", sod_cal_current()) else "")
    },
    width = 9, height = 6.75
  )

  sod_cal_points_display <- reactive({
    fit <- sod_cal_fit()
    req(isTRUE(fit$ok))
    sod_calibration_wells_table(fit)
  })

  output$sod_cal_table <- renderDT({
    df <- sod_cal_points_display()
    disp <- format_table_sig4(df)
    disp$`Concentration (U std/mL)` <- sprintf("%.2f", df$`Concentration (U std/mL)`)
    datatable(
      disp,
      selection = list(mode = "multiple"),
      options = list(pageLength = 25, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Tab 03 - remove / undo calibration wells -------------------------------
  # (both tables share the same data and undo history)

  sod_remove_cal_wells <- function(wells) {

    if (length(wells) == 0) {
      showNotification("Select at least one well to remove.", type = "warning")
      return(invisible(NULL))
    }

    current <- sod_cal_reg()
    remaining <- current[!current$Well %in% wells, , drop = FALSE]

    problem <- tryCatch(
      {
        sod_fit_by_plate(
          remaining,
          inhibition_min = input$sod_inhibition_min,
          inhibition_max = input$sod_inhibition_max
        )
        NULL
      },
      error = function(e) conditionMessage(e)
    )

    if (!is.null(problem)) {
      showNotification(
        paste0("This removal is not possible: ", problem),
        type = "error",
        duration = 8
      )
      return(invisible(NULL))
    }

    history <- sod_cal_reg_history()
    history[[length(history) + 1L]] <- current
    sod_cal_reg_history(history)

    sod_cal_reg(remaining)

    had_results <- !is.null(sod_replicate_data())
    sod_reset_activity()

    showNotification(
      paste0(
        "Selected wells removed and calibration curve recalculated. ",
        if (had_results) "SOD activities must be recalculated (tab 04. Enzyme Activity). " else "",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  }

  sod_undo_cal_wells <- function() {
    history <- sod_cal_reg_history()

    if (length(history) == 0) {
      showNotification("There is no calibration removal to undo.", type = "warning")
      return(invisible(NULL))
    }

    sod_cal_reg(history[[length(history)]])
    sod_cal_reg_history(history[-length(history)])

    had_results <- !is.null(sod_replicate_data())
    sod_reset_activity()

    showNotification(
      paste0(
        "Last calibration removal has been undone. ",
        if (had_results) "SOD activities must be recalculated (tab 04. Enzyme Activity)." else ""
      ),
      type = "message"
    )
  }

  observeEvent(input$sod_remove_cal_reg_wells, {
    req(sod_cal_reg())
    rows <- input$sod_cal_regression_table_rows_selected
    sod_remove_cal_wells(sod_cal_reg_display()$Well[rows])
  })

  observeEvent(input$sod_remove_cal_points, {
    req(sod_cal_reg())
    rows <- input$sod_cal_table_rows_selected
    sod_remove_cal_wells(sod_cal_points_display()$Well[rows])
  })

  plot_well_menu_server(input, output, session, "sod_cal_plot", function(well) {
    req(sod_cal_reg())
    sod_remove_cal_wells(well)
  })

  observeEvent(input$sod_undo_cal_wells_1, sod_undo_cal_wells())
  observeEvent(input$sod_undo_cal_wells_2, sod_undo_cal_wells())


  ## Tab 04 - linear regression of the sample wells -------------------------

  output$sod_smp_window_text <- renderText({
    if (is.null(sod_imported_samples())) {
      return("Import the data first (tab 02. Data Import).")
    }
    paste0(
      sod_describe_window(sod_window_smp(), "Regression window"),
      "\n(Same window as for the calibration wells, tab 03.)",
      sod_short_window_note(sod_window_smp())
    )
  })

  observeEvent(input$sod_run_smp_regression, {

    if (is.null(sod_imported_samples())) {
      showNotification("Import the data first (tab 02. Data Import).", type = "warning")
      return()
    }

    window <- sod_window_smp()

    if (!isTRUE(window$ok)) {
      showNotification(window$message, type = "error", duration = 8)
      return()
    }

    tryCatch(
      {
        reg <- sod_calculate_regression(sod_imported_samples()$data_long, window)

        sod_smp_reg(reg)
        sod_smp_reg_history(list())
        sod_smp_window_used(window)
        sod_reset_activity()

        showNotification("Linear regression of the sample wells completed.", type = "message")
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  sod_smp_reg_display <- reactive({
    req(sod_smp_reg())
    sod_smp_reg() |>
      sod_flag_r2(input$sod_smp_well_r2) |>
      select(Well, SampleID, Slope, R2, R2_OK, N)
  })

  kinetic_view_server(
    input, output, session, "sod_", "smp_kinetic",
    choices = reactive(kinetic_well_choices(sod_imported_samples()$data_long)),
    table_id = "sod_smp_regression_table",
    rows = reactive(sod_smp_reg_display()$Well),
    draw = function(well) sod_plot_kinetic(sod_imported_samples()$data_long, sod_smp_reg(), sod_smp_window_used(), well)
  )

  output$sod_smp_regression_table <- renderDT({
    r2_datatable(sod_smp_reg_display())
  })

  output$sod_smp_r2_warning <- renderUI({
    sod_r2_warning_ui(sod_smp_reg_display())
  })

  observeEvent(input$sod_remove_smp_reg_wells, {
    req(sod_smp_reg())

    rows <- input$sod_smp_regression_table_rows_selected

    if (length(rows) == 0) {
      showNotification("Select at least one well to remove.", type = "warning")
      return()
    }

    wells <- sod_smp_reg_display()$Well[rows]
    current <- sod_smp_reg()
    remaining <- current[!current$Well %in% wells, , drop = FALSE]

    problem <- tryCatch(
      {
        sod_blank_references_by_plate(remaining)
        if (!any(sod_is_sample(remaining$SampleID))) {
          stop("At least one sample well must remain.")
        }
        NULL
      },
      error = function(e) conditionMessage(e)
    )

    if (!is.null(problem)) {
      showNotification(
        paste0("This removal is not possible: ", problem),
        type = "error",
        duration = 8
      )
      return()
    }

    history <- sod_smp_reg_history()
    history[[length(history) + 1L]] <- current
    sod_smp_reg_history(history)

    sod_smp_reg(remaining)
    sod_reset_activity()

    showNotification(
      "Selected wells removed. You can use 'Undo last removal' to restore the previous set.",
      type = "message"
    )
  })

  observeEvent(input$sod_undo_smp_reg_wells, {
    history <- sod_smp_reg_history()

    if (length(history) == 0) {
      showNotification("There is no regression removal to undo.", type = "warning")
      return()
    }

    sod_smp_reg(history[[length(history)]])
    sod_smp_reg_history(history[-length(history)])
    sod_reset_activity()

    showNotification("Last regression removal has been undone.", type = "message")
  })

  output$sod_smp_blank_text <- renderPrint({
    req(sod_smp_reg())

    all_blanks <- tryCatch(
      sod_blank_references_by_plate(sod_smp_reg()),
      error = function(e) list(error = conditionMessage(e))
    )

    if (!is.null(all_blanks$error)) {
      cat(all_blanks$error)
      return(invisible(NULL))
    }

    for (k in seq_along(all_blanks)) {
      blanks <- all_blanks[[k]]
      if (length(all_blanks) > 1) cat("---", names(all_blanks)[k], "---\n")
      cat("Mean Blank2 slope (without mercaptoethanol):", format_sig4(blanks$mean_blank2), "a.u./min\n")
      cat("  -> subtracted from every slope of the same plate.\n")
      cat("Mean corrected Blank1 slope (with mercaptoethanol):", format_sig4(blanks$reference), "a.u./min\n")
      cat("  -> 100% NADH oxidation = 0% inhibition reference for the samples of this plate.\n")
      for (note in blanks$notes) {
        cat("Note:", note, "\n")
      }
    }
    cat("a.u. = arbitrary units (absorbance is dimensionless).\n")
  })


  ## Tab 04 - SOD activity --------------------------------------------------

  observeEvent(input$sod_standard_volume, {
    if (!is.null(sod_replicate_data())) {
      sod_reset_activity()
      showNotification(
        "Volume of standard changed: SOD activities must be recalculated (tab 04. Enzyme Activity).",
        type = "warning"
      )
    }
  }, ignoreInit = TRUE)

  observeEvent(input$sod_calculate_activity, {

    if (is.null(sod_cal_reg())) {
      showNotification("Build the calibration curve first (tab 03. Calibration Curve).", type = "warning")
      return()
    }

    fits <- sod_cal_fits_all()
    bad <- names(fits)[!vapply(fits, function(f) isTRUE(f$ok), logical(1))]

    if (length(bad) > 0) {
      showNotification(
        paste0(curve_title("Calibration curve", bad[1], length(fits)), ": ", fits[[bad[1]]]$message),
        type = "error", duration = 10
      )
      return()
    }

    if (is.null(sod_smp_reg())) {
      showNotification("Run the linear regression of the sample wells first.", type = "warning")
      return()
    }

    tryCatch(
      {
        n_plates <- sod_imported_smp()$n_plates
        assignment <- curve_assignment(
          n_plates, as.integer(names(fits)), curve_choices(input, "sod_", n_plates)
        )
        result <- sod_calculate_activity(
          regression_data = sod_smp_reg(),
          fit = fits,
          dilution_table = sod_dilution_data(),
          standard_volume_uL = input$sod_standard_volume,
          curve_for = assignment
        )
        sod_curve_used(assignment)

        sod_replicate_data(result$replicates)
        sod_replicate_history(list())
        sod_activity_info(result$info)
        sod_reset_specific()

        showNotification("SOD activities calculated successfully.", type = "message")
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  output$sod_activity_info_text <- renderPrint({
    req(sod_activity_info())
    info <- sod_activity_info()

    fmt2 <- function(v) sprintf("%.2f", v)
    cat("Calibration curve:\n")
    if (length(sod_cal_fits_all()) > 1) {
      cat("  Curve used:", plate_value_text(info$curve), "\n")
    }
    cat("  Slope (a):", plate_value_text(info$slope, format_sig4), "1/%\n")
    cat("  Intercept (b):", plate_value_text(info$intercept, format_sig4), "\n")
    cat("  R\u00b2:", plate_value_text(info$r2, format_sig4), "\n")
    cat("  Calibration range (% inhibition):", plate_value_text(info$min_inhibition, fmt2), "-",
        plate_value_text(info$max_inhibition, fmt2), "\n")
    cat("Samples:\n")
    cat("  Mean Blank2 slope:", plate_value_text(info$mean_blank2, format_sig4), "a.u./min\n")
    cat("  Corrected Blank1 slope:", plate_value_text(info$reference, format_sig4), "a.u./min")
  })

  output$sod_range_warning <- renderUI({
    req(sod_replicate_data())
    d <- sod_replicate_data()
    outside <- d |> filter(Status == "Outside calibration range")
    invalid <- d |> filter(str_detect(Status, "^Invalid"))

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
          paste0(
            nrow(invalid), " invalid well(s): ",
            paste(invalid$Well, collapse = ", "),
            ". No activity calculated. A % inhibition <= 0% means that the ",
            "well oxidizes NADH at least as fast as Blank1 (interference from ",
            "the extract, or too much extract: dilute it further)."
          )
        )
      }
    )
  })

  sod_replicate_display <- reactive({
    req(sod_replicate_data())
    sod_replicate_data() |>
      sod_flag_r2(input$sod_smp_well_r2)
  })

  output$sod_replicate_table <- renderDT({
    df <- sod_replicate_display()
    r2_datatable(df) |>
      formatStyle(
        "Status",
        color = styleEqual(
          c("Outside calibration range", "Invalid: % inhibition <= 0%",
            "Invalid: % inhibition >= 100%", "Invalid: no slope"),
          c("#b35c00", "#b00020", "#b00020", "#b00020")
        ),
        fontWeight = styleEqual(
          c("Outside calibration range", "Invalid: % inhibition <= 0%",
            "Invalid: % inhibition >= 100%", "Invalid: no slope"),
          rep("600", 4)
        )
      )
  })

  sod_mean_results <- reactive({
    req(sod_replicate_data())
    sod_create_mean_results(sod_replicate_data(), include_outside = isTRUE(input$sod_include_outside))
  })

  observeEvent(input$sod_include_outside, {
    sod_reset_specific()
  }, ignoreInit = TRUE)

  output$sod_mean_table <- renderDT({
    datatable(
      format_table_sig4(sod_mean_results()),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  sod_dilution_check_data <- reactive({
    req(sod_replicate_data())
    sod_dilution_check(sod_mean_results())
  })

  # Extracts analyzed at several dilutions, from the sample plate layout
  sod_dilution_series <- reactive({
    ids <- tryCatch(sod_sample_ids(sod_smp$long()), error = function(e) character(0))
    ids <- ids[str_detect(ids, SOD_DILUTION_SUFFIX)]
    base <- sod_base_name(ids)
    unique(base[duplicated(base)])
  })

  # Dilution linearity check (tab 01. Plate Layout): explanation until the
  # activities are calculated (tab 04), then the result of the check.
  sod_dilution_message <- function() {
    series <- sod_dilution_series()
    if (length(series) == 0) {
      return(p(em(
        "No extracts were analyzed at multiple dilutions. The dilution linearity ",
        "check is optional, but recommended when establishing this SOD assay for a ",
        "new biological tissue or a new species: the activity of the undiluted extract ",
        "must not depend on the dilution. To perform it, analyze the same extract at ",
        "several dilutions (SampleIDs such as T1I1_d32 and T1I1_d64, see the plate ",
        "nomenclature above)."
      )))
    }
    chk <- if (is.null(sod_replicate_data())) NULL else sod_dilution_check_data()
    if (is.null(chk)) {
      return(p(em(
        "Extract(s) analyzed at multiple dilutions: ", paste(series, collapse = ", "),
        span(". The activities of the undiluted extract obtained at each dilution will be ", .noWS = "before"),
        "compared here once the SOD activities are calculated (tab 04. Enzyme Activity)."
      )))
    }

    bad <- chk$Extract[chk$Consistent == "No"]

    if (length(bad) == 0) {
      div(
        class = "success-text",
        paste0(
          "The activities obtained at the different dilutions agree within ",
          SOD_DILUTION_TOLERANCE, "% for every extract."
        )
      )
    } else {
      div(
        class = "warning-text",
        paste0(
          "The activity depends on the dilution (difference > ", SOD_DILUTION_TOLERANCE,
          "%) for: ", paste(bad, collapse = ", "), ". Use the dilution(s) ",
          "giving consistent results, preferably those with a % inhibition ",
          "close to 50%."
        )
      )
    }
  }

  output$sod_dilution_check_message <- renderUI(sod_dilution_message())

  # Reminder in tab 04, below the mean results
  output$sod_dilution_check_pointer <- renderUI({
    req(sod_replicate_data())
    if (length(sod_dilution_series()) == 0) return(NULL)
    tagList(br(), h3("Dilution linearity check"),
            p("Shown in tab 01. Plate Layout, below the table of dilution factors:"),
            sod_dilution_message())
  })

  output$sod_dilution_check_table <- renderDT({
    chk <- sod_dilution_check_data()
    req(chk)
    datatable(
      format_table_sig4(chk),
      options = list(pageLength = 15, scrollX = TRUE, dom = "t"),
      rownames = FALSE
    )
  })

  observeEvent(input$sod_remove_replicates, {
    req(sod_replicate_data())

    rows <- input$sod_replicate_table_rows_selected

    if (length(rows) == 0) {
      showNotification("Select at least one technical replicate row to remove.", type = "warning")
      return()
    }

    current <- sod_replicate_data()
    wells <- sod_replicate_display()$Well[rows]
    remaining <- current[!current$Well %in% wells, , drop = FALSE]

    if (nrow(remaining) == 0) {
      showNotification("At least one technical replicate must remain.", type = "error")
      return()
    }

    history <- sod_replicate_history()
    history[[length(history) + 1L]] <- current
    sod_replicate_history(history)

    sod_replicate_data(remaining)
    sod_reset_specific()

    showNotification(
      paste0(
        "Selected technical replicates removed and mean results recalculated. ",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  })

  observeEvent(input$sod_undo_replicates, {
    history <- sod_replicate_history()

    if (length(history) == 0) {
      showNotification("There is no technical replicate removal to undo.", type = "warning")
      return()
    }

    sod_replicate_data(history[[length(history)]])
    sod_replicate_history(history[-length(history)])
    sod_reset_specific()

    showNotification(
      "Last technical replicate removal has been undone and mean results recalculated.",
      type = "message"
    )
  })


  ## Tab 05 - specific activity ---------------------------------------------

  sod_protein_source <- protein_source_server(input, output, "sod_", prot_tab_means)

  observeEvent(input$sod_calculate_specific_activity, {

    if (is.null(sod_replicate_data())) {
      sod_specific_status(
        list(type = "warning", text = "Calculate the SOD activity first (tab 04. Enzyme Activity).")
      )
      sod_specific_data(NULL)
      return()
    }

    source <- sod_protein_source()

    if (!isTRUE(source$ok)) {
      sod_specific_status(list(type = "warning", text = source$message))
      sod_specific_data(NULL)
      return()
    }

    attached <- attach_proteins(
      sod_mean_results() |>
        select(
          SampleID,
          N_used,
          `Mean SOD activity (U/mL)`,
          `SD SOD activity (U/mL)`
        ),
      source
    )

    attached$data <- attached$data |>
      mutate(
        `SOD specific activity (U/mg protein)` =
          `Mean SOD activity (U/mL)` / `Protein concentration (mg/mL)`
      )

    sod_specific_data(attached$data)
    sod_specific_source(source$label)
    sod_specific_status(protein_status_message(attached, source, "Specific activity"))
  })

  output$sod_specific_activity_message <- renderUI({
    status <- sod_specific_status()
    req(status)
    div(
      class = if (status$type == "success") "success-text" else "warning-text",
      status$text
    )
  })

  output$sod_specific_activity_table <- renderDT({
    req(sod_specific_data())
    datatable(
      format_table_sig4(sod_specific_data()),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Tab 06 - Excel export --------------------------------------------------

  output$sod_download_results <- downloadHandler(

    filename = function() {
      paste0("BEATOX_SOD_activity_", Sys.Date(), ".xlsx")
    },

    content = function(file) {

      req(input$sod_export_sheets)

      sel <- input$sod_export_sheets
      wb <- createWorkbook()
      skipped <- character(0)

      add_sheet <- function(name, df) {
        addWorksheet(wb, name)
        writeData(wb, name, df)
      }

      if ("plate_smp" %in% sel) {
        add_plate_sheets(add_sheet, sod_smp$plates(), label = "Plate Layout")
      }

      if ("dilution" %in% sel) {
        if (nrow(sod_dilution_data()) == 0) {
          skipped <- c(skipped, "Sample Table")
        } else {
          add_sheet("Sample Table", check_sample_table(sod_dilution_data()))
        }
      }

      if ("clean_cal" %in% sel) {
        if (is.null(sod_imported_cal())) {
          skipped <- c(skipped, "Clean Data - Calibration")
        } else {
          add_sheet("Clean Data - Calibration", round_numeric(sod_imported_cal()$data_long))
        }
      }

      if ("clean_smp" %in% sel) {
        if (is.null(sod_imported_smp())) {
          skipped <- c(skipped, "Clean Data - All Wells")
        } else {
          add_sheet("Clean Data - All Wells", round_numeric(sod_imported_smp()$data_long))
        }
      }

      if ("reg_cal" %in% sel) {
        if (is.null(sod_cal_reg())) {
          skipped <- c(skipped, "Linear Regression - Calibration")
        } else {
          add_sheet(
            "Regression - Calibration",
            round_numeric(sod_flag_r2(sod_cal_reg(), input$sod_cal_well_r2))
          )
        }
      }

      fits <- if (!is.null(sod_cal_reg())) sod_cal_fits_all() else list()
      fit_ok <- length(fits) > 0 && all(vapply(fits, function(f) isTRUE(f$ok), logical(1)))

      if ("cal_params" %in% sel) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Curve")
        } else {
          add_sheet("Calibration Curve", sod_cal_params_table(fits, sod_curve_used()))
        }
      }

      if ("cal_points" %in% sel) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Wells")
        } else {
          add_sheet("Calibration Wells", round_numeric(sod_cal_points_table(fits)))
        }
      }

      if ("reg_smp" %in% sel) {
        if (is.null(sod_smp_reg())) {
          skipped <- c(skipped, "Linear Regression - Samples")
        } else {
          add_sheet(
            "Regression - Samples",
            round_numeric(sod_flag_r2(sod_smp_reg(), input$sod_smp_well_r2))
          )
        }
      }

      if ("replicate" %in% sel) {
        if (is.null(sod_replicate_data())) {
          skipped <- c(skipped, "Technical Replicates")
        } else {
          add_sheet(
            "Technical Replicates",
            round_numeric(sod_flag_r2(sod_replicate_data(), input$sod_smp_well_r2))
          )
        }
      }

      if ("mean" %in% sel) {
        if (is.null(sod_replicate_data())) {
          skipped <- c(skipped, "Mean Results")
        } else {
          add_sheet("Mean Results", round_numeric(sod_mean_results()))
        }
      }

      if ("dil_check" %in% sel) {
        chk <- if (is.null(sod_replicate_data())) NULL else sod_dilution_check_data()
        if (is.null(chk)) {
          skipped <- c(skipped, "Dilution Linearity Check (no extract assayed at several dilutions)")
        } else {
          add_sheet("Dilution Check", round_numeric(chk))
        }
      }

      if ("specific" %in% sel) {
        if (is.null(sod_specific_data())) {
          skipped <- c(skipped, "Specific Activity")
        } else {
          add_sheet("Specific Activity", round_numeric(sod_specific_data()))
        }
      }

      if ("parameters" %in% sel) {
        w_cal <- sod_cal_window_used()
        w_smp <- sod_smp_window_used()
        fmt_window <- function(w) {
          if (is.null(w)) "not calculated" else sprintf("%.2f - %.2f min (%d points)", w$start, w$end, w$n)
        }

        add_sheet(
          "Analysis Parameters",
          flag_defaults(data.frame(
            Parameter = c(
              "Method",
              "Requested regression window",
              "Regression window used - calibration wells",
              "Regression window used - sample wells",
              "R\u00b2 threshold - calibration wells",
              "R\u00b2 threshold - calibration curve",
              "R\u00b2 threshold - sample wells",
              "R\u00b2 acceptance rule",
              "Working range of % inhibition (standards)",
              "Volume of standard solution in the wells",
              "Wells outside the calibration range included in the means",
              "Unit of SOD activity",
              "a.u."
            ),
            Value = c(
              paste0(
                "Paoletti et al., 1986 (https://doi.org/", REF_DOI[["paoletti"]],
                "), adapted to microplates by Noury (2016, ", INERIS_URL, ")"
              ),
              paste0(input$sod_window_start, " - ", input$sod_window_end, " min"),
              fmt_window(w_cal),
              fmt_window(w_smp),
              as.character(input$sod_cal_well_r2),
              as.character(input$sod_curve_r2),
              as.character(input$sod_smp_well_r2),
              "R\u00b2 >= threshold",
              paste0(input$sod_inhibition_min, " - ", input$sod_inhibition_max, "%"),
              paste0(input$sod_standard_volume, " \u00b5L"),
              ifelse(isTRUE(input$sod_include_outside), "Yes", "No"),
              paste0(
                "1 U = amount of SOD inhibiting the rate of NADH oxidation by 50% ",
                "under the assay conditions (Paoletti et al., 1986); ",
                "activity = [SOD] / [SOD] at 50% inhibition x (V standard / V sample) x dilution factor"
              ),
              AU_NOTE
            ),
            stringsAsFactors = FALSE
          ), list("Requested regression window" = c(SOD_DEFAULT_WINDOW_START, SOD_DEFAULT_WINDOW_END), "R\u00b2 threshold - calibration wells" = DEFAULT_R2_THRESHOLD, "R\u00b2 threshold - calibration curve" = DEFAULT_R2_THRESHOLD, "R\u00b2 threshold - sample wells" = DEFAULT_R2_THRESHOLD, "Working range of % inhibition (standards)" = c(SOD_DEFAULT_INHIBITION_MIN, SOD_DEFAULT_INHIBITION_MAX), "Volume of standard solution in the wells" = SOD_DEFAULT_STANDARD_VOLUME, "Wells outside the calibration range included in the means" = "No"))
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
          function() sod_plot_calibration(
            fits[[p]], main = curve_title("SOD calibration curve", p, length(fits))
          )
        })
        add_calibration_figure(wb, draws, placements = list(
          "Calibration Wells" = ncol(sod_cal_points_table(fits)),
          "Calibration Curve" = ncol(sod_cal_params_table(fits))
        ))
      }

      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  # Example mode: layouts, sample table and files already loaded (plate 1:
  # standards of the calibration curve; plates 2-4: samples)
  if (!is.null(ex)) isolate({
    ex_layouts <- c(ex$cal_layout, ex$smp_layouts)
    ex_files <- c(ex$cal_file, ex$smp_files)
    sod_smp$set_plates(lapply(ex_layouts, example_layout))
    sod_smp$validate()
    sod_imported_smp(import_samples_plates(
      sod_smp, lapply(ex_files, beatox_example_file),
      function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
      label = "Data file"
    ))
    sod_import_snapshot(list(
      files = list(plates = ex_files),
      layouts = sod_smp$plates()
    ))
  })

  # Settings of the current results, for the R code module
  log_register(log, "sod", function() {
    reps <- sod_replicate_data()
    snap <- sod_import_snapshot()
    info <- sod_activity_info()
    win <- sod_smp_window_used()
    if (is.null(reps) || is.null(snap) || is.null(info) || is.null(win)) return(NULL)
    c(snap, list(
      sample_table = sod_dilution_data(),
      # curve of each plate: only needed with several curves
      curve_for = if (length(sod_cal_fits_all()) > 1) sod_curve_used() else NULL,
      window_start = win$requested_start,
      window_end = win$requested_end,
      removed_calibration_wells = removed_from_history(sod_cal_reg_history(), sod_cal_reg()),
      inhibition_min = input$sod_inhibition_min,
      inhibition_max = input$sod_inhibition_max,
      removed_regression_wells = removed_from_history(sod_smp_reg_history(), sod_smp_reg()),
      standard_volume = info$standard_volume,
      removed_wells = removed_from_history(sod_replicate_history(), reps),
      include_outside = isTRUE(input$sod_include_outside),
      proteins = protein_source_state(input, "sod_", !is.null(sod_specific_data()))
    ))
  })
}
