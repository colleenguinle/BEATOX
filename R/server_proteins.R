#' Server logic of the Proteins (Bradford) module.
#' @return A reactive with the mean protein concentrations of the
#'   Proteins module, used by the other modules for normalization.
#' @noRd
proteins_server <- function(input, output, session, example = FALSE, log = NULL) {

  ex <- if (isTRUE(example)) EXAMPLE_SETTINGS$proteins else NULL

  # Proteins module - reactive storage =======================================
  # Every plate may hold blanks, standards and samples. Each plate with
  # standards gives a calibration curve (its blanks and standards); the
  # samples of a plate use the curve of their own plate, or, for a plate
  # without standards, the only curve or the curve chosen in tab 03.

  # Plate(s): layouts, validation, status (see utils_plates.R)
  prot_smp <- samples_plates_server(
    input, output, session, "prot_", "plate_smp_table", "validate_plate_smp",
    "plate_smp_status", function(l) prot_validate_plate(l, "plate"), prot_print_plate_status,
    n_default = if (is.null(ex)) 1L else 1L + length(ex$smp_layouts),
    module_key = "Proteins"
  )
  prot_plate_smp_validation <- prot_smp$validation

  # Data of every plate (all wells, "P<plate>-<well>" with several plates)
  prot_imported_smp <- reactiveVal(NULL)
  # Files and layouts used for the import (R code module)
  prot_import_snapshot <- reactiveVal(NULL)

  # Blank and standard wells of the plates with standards
  prot_imported_cal <- reactive({
    imp <- prot_imported_smp()
    if (is.null(imp)) return(NULL)
    std <- prot_standard_plates(imp$data_long)
    list(data_long = bind_rows(lapply(std, function(p) prot_calibration_rows(imp$data_long, p))))
  })

  # Calibration points and removal history of each curve (lists named by
  # the plate of the curve)
  prot_cal_points_all <- reactiveVal(list())
  prot_cal_history_all <- reactiveVal(list())
  # Plate of the curve used by each plate (last calculation)
  prot_curve_used <- reactiveVal(NULL)

  # Curve shown in tab 03 (plate number, as text)
  prot_cal_current <- reactive({
    ids <- names(prot_cal_points_all())
    if (length(ids) == 0) return(NULL)
    sel <- input$prot_cal_curve
    if (!is.null(sel) && sel %in% ids) sel else ids[1]
  })

  # Points and history of the curve shown (read, or write with a value)
  prot_cal_points <- function(value) {
    if (missing(value)) {
      cur <- prot_cal_current()
      if (is.null(cur)) return(NULL)
      return(prot_cal_points_all()[[cur]])
    }
    cur <- isolate(prot_cal_current())
    all <- isolate(prot_cal_points_all())
    all[[cur]] <- value
    prot_cal_points_all(all)
  }

  prot_cal_history <- function(value) {
    if (missing(value)) {
      cur <- prot_cal_current()
      if (is.null(cur)) return(list())
      h <- prot_cal_history_all()[[cur]]
      return(if (is.null(h)) list() else h)
    }
    cur <- isolate(prot_cal_current())
    all <- isolate(prot_cal_history_all())
    all[[cur]] <- value
    prot_cal_history_all(all)
  }

  prot_replicate_data <- reactiveVal(NULL)
  prot_replicate_history <- reactiveVal(list())
  prot_protein_info <- reactiveVal(NULL)

  prot_reset_protein <- function() {
    prot_replicate_data(NULL)
    prot_replicate_history(list())
    prot_protein_info(NULL)
  }

  prot_reset_calibration <- function() {
    prot_cal_points_all(list())
    prot_cal_history_all(list())
    prot_curve_used(NULL)
    prot_reset_protein()
  }


  ## Sample table: dilution factors (filled from the sample plate) ----------

  prot_sample_table <- sample_table_server(
    input,
    output,
    prefix = "prot_",
    ids_reactive = reactive(prot_sample_ids(prot_smp$long())),
    with_volume = FALSE,
    initial = if (!is.null(ex)) example_initial_table(ex$smp_layouts, prot_sample_ids, ex$dilution),
    on_change = function() {
      if (!is.null(prot_replicate_data())) {
        prot_reset_protein()
        showNotification(
          "Dilution factors changed: protein concentrations must be recalculated (tab 04. Protein Concentration).",
          type = "warning"
        )
      }
    }
  )

  output$prot_sample_table_preview <- renderTable({
    df <- prot_sample_table()
    validate(need(nrow(df) > 0, "Enter the sample names on the plate(s) (tab 01. Plate Layout) first."))
    check_sample_table(df)
  })
  outputOptions(output, "prot_sample_table_preview", suspendWhenHidden = FALSE)


  ## Import the data files ---------------------------------------------------

  observeEvent(input$prot_import_data, {

    files <- samples_file_paths(input, "prot_", "samples_file")

    if (any(vapply(files[seq_len(prot_smp$n())], is.null, logical(1)))) {
      showNotification("Upload one data file per plate.", type = "warning")
      return()
    }

    # Plate layouts read in the data files (tab 01 skipped)
    if (layout_from_files(input, "prot_")) {
      ok <- tryCatch(
        {
          prot_smp$from_files(files, "Data file")
          TRUE
        },
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 15)
          FALSE
        }
      )
      if (!ok) return()
    }

    if (is.null(prot_plate_smp_validation())) {
      showNotification(
        "Validate the plate layout(s) before importing the data.",
        type = "warning"
      )
      return()
    }

    tryCatch(
      {
        imp <- import_samples_plates(
          prot_smp, files,
          function(f, l) prot_import_endpoint(file = f, plate_long = l),
          label = "Data file"
        )
        if (length(prot_standard_plates(imp$data_long)) == 0) {
          stop(
            "No plate contains standards (Std...): at least one plate must hold the ",
            "standards and blanks of the calibration curve.",
            call. = FALSE
          )
        }

        prot_imported_smp(imp)
        prot_import_snapshot(list(
          files = list(plates = samples_file_names(input, "prot_", "samples_file", prot_smp$n())),
          layouts = prot_smp$plates()
        ))
        prot_reset_calibration()

        showNotification(
          paste0(
            "Data imported successfully.",
            if (layout_from_files(input, "prot_")) LAYOUT_FROM_FILES_NOTE else ""
          ),
          type = "message",
          duration = if (layout_from_files(input, "prot_")) 10 else 5
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })


  output$prot_import_summary <- renderTable({
    req(prot_imported_smp())

    smp <- prot_imported_smp()
    std <- prot_standard_plates(smp$data_long)

    info <- function(x) c(x$sheet, x$format, as.character(x$n_measured), as.character(x$n_used))
    out <- data.frame(
      Parameter = c(
        "Sheet",
        "Detected layout",
        "Wells measured in the file",
        "Wells used (assigned in the layout)",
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

  output$prot_well_check <- renderText({
    req(prot_imported_smp())

    describe <- function(x, label) {
      msg <- paste0(
        label,
        ": all assigned wells were found in the file."
      )
      if (length(x$ignored_wells) > 0) {
        msg <- paste0(
          msg,
          " Wells present in the file but not in the layout were ",
          "ignored (",
          paste(x$ignored_wells, collapse = ", "),
          ")."
        )
      }
      if (nzchar(x$note)) {
        msg <- paste0(msg, " ", x$note)
      }
      msg
    }

    paste(vapply(seq_along(prot_imported_smp()$per_plate), function(k) {
      describe(prot_imported_smp()$per_plate[[k]], plate_labels(prot_imported_smp()$n_plates, "Plate")[k])
    }, character(1)), collapse = "\n")
  })


  ## Clean data tables and downloads -----------------------------------------

  output$prot_cal_long_table <- renderDT({
    req(prot_imported_cal())
    datatable(
      format_table_sig4(prot_imported_cal()$data_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$prot_cal_wide_table <- renderDT({
    req(prot_imported_cal())
    datatable(
      format_table_sig4(prot_to_wide_format(prot_imported_cal()$data_long)),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$prot_smp_long_table <- renderDT({
    req(prot_imported_smp())
    datatable(
      format_table_sig4(prot_imported_smp()$data_long),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$prot_smp_wide_table <- renderDT({
    req(prot_imported_smp())
    datatable(
      format_table_sig4(prot_to_wide_format(prot_imported_smp()$data_long)),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  output$prot_download_cal_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_bradford_calibration_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(prot_imported_cal())
      openxlsx::write.xlsx(
        round_numeric(prot_imported_cal()$data_long),
        file
      )
    }
  )

  output$prot_download_cal_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_bradford_calibration_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(prot_imported_cal())
      openxlsx::write.xlsx(
        round_numeric(prot_to_wide_format(prot_imported_cal()$data_long)),
        file
      )
    }
  )

  output$prot_download_smp_wide <- downloadHandler(
    filename = function() {
      paste0("BEATOX_bradford_samples_data_wide_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(prot_imported_smp())
      openxlsx::write.xlsx(
        round_numeric(prot_to_wide_format(prot_imported_smp()$data_long)),
        file
      )
    }
  )

  output$prot_download_smp_long <- downloadHandler(
    filename = function() {
      paste0("BEATOX_bradford_samples_data_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      req(prot_imported_smp())
      openxlsx::write.xlsx(
        round_numeric(prot_imported_smp()$data_long),
        file
      )
    }
  )


  ## Calibration curve -------------------------------------------------------

  fit_or_message <- function(points) {
    tryCatch(
      prot_fit_calibration(points, include_blank = isTRUE(input$prot_include_blank)),
      error = function(e) list(ok = FALSE, message = conditionMessage(e))
    )
  }

  # Curve shown in tab 03
  prot_cal_fit <- reactive({
    req(prot_cal_points())
    fit_or_message(prot_cal_points())
  })

  # Every curve (list named by the plate of the curve)
  prot_cal_fits_all <- reactive({
    lapply(prot_cal_points_all(), fit_or_message)
  })

  observeEvent(input$prot_calculate_calibration, {

    if (is.null(prot_imported_smp())) {
      showNotification(
        "Import the data first (tab 02. Data Import).",
        type = "warning"
      )
      return()
    }

    tryCatch(
      {
        points <- prot_all_calibration_points(prot_imported_smp()$data_long)

        # Check that every curve can be fitted before storing them.
        for (p in names(points)) {
          tryCatch(
            prot_fit_calibration(points[[p]], include_blank = isTRUE(input$prot_include_blank)),
            error = function(e) stop(
              curve_title("Calibration curve", p, length(points)), ": ", conditionMessage(e),
              call. = FALSE
            )
          )
        }

        prot_cal_points_all(points)
        prot_cal_history_all(setNames(rep(list(list()), length(points)), names(points)))
        prot_reset_protein()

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

  observeEvent(
    input$prot_include_blank,
    {
      if (!is.null(prot_replicate_data())) {
        prot_reset_protein()
        showNotification(
          "The calibration curve changed: protein concentrations must be recalculated.",
          type = "warning"
        )
      }
    },
    ignoreInit = TRUE
  )

  # Choice of the curve shown, and of the curve of the plates without
  # standards (when several plates have standards)
  output$prot_cal_curve_ui <- renderUI({
    ids <- names(prot_cal_points_all())
    req(length(ids) > 0)
    n_plates <- prot_imported_smp()$n_plates
    tagList(
      if (length(ids) > 1) {
        selectInput(
          "prot_cal_curve", "Calibration curve shown",
          choices = setNames(ids, paste("Curve of plate", ids)),
          selected = isolate(prot_cal_current())
        )
      },
      curve_assignment_ui("prot_", n_plates, as.integer(ids))
    )
  })

  observeEvent(curve_choices(input, "prot_", MAX_SAMPLES_PLATES), {
    if (!is.null(prot_replicate_data())) {
      prot_reset_protein()
      showNotification(
        "The calibration curve of a plate changed: protein concentrations must be recalculated.",
        type = "warning"
      )
    }
  }, ignoreInit = TRUE)

  output$prot_cal_message <- renderUI({
    fit <- prot_cal_fit()

    if (!isTRUE(fit$ok)) {
      return(div(class = "warning-text", fit$message))
    }

    if (!r2_ok(fit$r2, input$prot_r2_threshold)) {
      div(
        class = "warning-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") is below the selected threshold (",
          input$prot_r2_threshold, ")."
        )
      )
    } else {
      div(
        class = "success-text",
        paste0(
          "R\u00b2 (", sprintf("%.4f", fit$r2), ") meets the selected threshold (",
          input$prot_r2_threshold, ")."
        )
      )
    }
  })

  output$prot_cal_parameters <- renderTable({
    fit <- prot_cal_fit()
    req(isTRUE(fit$ok))

    data.frame(
      Parameter = c(
        "Slope (a)",
        "Intercept (b)",
        "R\u00b2",
        "Number of points in the regression",
        "Mean Blank absorbance (plate of the curve)",
        "Calibration range"
      ),
      Value = c(
        format_sig4(fit$slope),
        format_sig4(fit$intercept),
        format_sig4(fit$r2),
        as.character(fit$n_points),
        format_sig4(fit$mean_blank),
        paste0(fit$min_conc, " - ", fit$max_conc)
      ),
      Unit = c(
        "a.u.\u00b7mL/mg",
        "a.u.",
        "",
        "wells",
        "a.u.",
        "mg/mL"
      ),
      stringsAsFactors = FALSE
    )
  })

  output$prot_cal_plot <- renderPlot({
    fit <- prot_cal_fit()
    req(isTRUE(fit$ok))
    title <- curve_title("Bradford calibration curve", prot_cal_current(), length(prot_cal_points_all()))
    hover_capture(session, "prot_cal_plot", prot_plot_calibration(fit, main = title))
  })

  hover_tooltip_server(input, output, session, "prot_cal_plot")

  figure_download_server(
    input, output, "prot_cal_plot_dl",
    draw = function() {
      fit <- prot_cal_fit()
      req(isTRUE(fit$ok))
      prot_plot_calibration(
        fit,
        main = curve_title("Bradford calibration curve", prot_cal_current(), length(prot_cal_points_all()))
      )
    },
    file_stem = function() {
      paste0("BEATOX_bradford_calibration_curve",
             if (length(prot_cal_points_all()) > 1) paste0("_plate", prot_cal_current()) else "")
    },
    width = 9, height = 6.75
  )

  output$prot_cal_table <- renderDT({
    req(prot_cal_points())
    fit <- prot_cal_fit()

    if (isTRUE(fit$ok)) {
      df <- fit$points |>
        transmute(
          Well,
          SampleID,
          `Concentration (mg/mL)` = sprintf("%.2f", Concentration_mg_mL),
          Absorbance,
          `Blank-corrected absorbance` = Corrected_Absorbance,
          `In the curve` = ifelse(In_fit, "Yes", "No")
        )
    } else {
      df <- prot_cal_points()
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
  prot_remove_cal_wells <- function(wells) {
    current <- prot_cal_points()
    remaining <- current[!current$Well %in% wells, , drop = FALSE]
    if (nrow(remaining) == nrow(current)) {
      return(invisible(NULL))
    }

    valid <- tryCatch(
      {
        prot_fit_calibration(
          remaining,
          include_blank = isTRUE(input$prot_include_blank)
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

    history <- prot_cal_history()
    history[[length(history) + 1L]] <- current
    prot_cal_history(history)

    prot_cal_points(remaining)

    had_results <- !is.null(prot_replicate_data())
    prot_reset_protein()

    showNotification(
      paste0(
        if (length(wells) == 1) paste0("Well ", wells, " removed") else "Selected wells removed",
        " and calibration curve recalculated. ",
        if (had_results) "Protein concentrations must be recalculated. " else "",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  }

  observeEvent(input$prot_remove_cal_points, {
    req(prot_cal_points())

    selected <- input$prot_cal_table_rows_selected

    if (length(selected) == 0) {
      showNotification(
        "Select at least one calibration well to remove.",
        type = "warning"
      )
      return()
    }

    # wells of the selected rows of the table (the table shows the
    # wells of the fit when the curve could be fitted)
    fit <- prot_cal_fit()
    shown <- if (isTRUE(fit$ok)) fit$points$Well else prot_cal_points()$Well
    prot_remove_cal_wells(shown[selected])
  })

  plot_well_menu_server(input, output, session, "prot_cal_plot", function(well) {
    req(prot_cal_points())
    prot_remove_cal_wells(well)
  })

  observeEvent(input$prot_undo_cal_points, {
    history <- prot_cal_history()

    if (length(history) == 0) {
      showNotification(
        "There is no calibration removal to undo.",
        type = "warning"
      )
      return()
    }

    previous <- history[[length(history)]]
    prot_cal_history(history[-length(history)])
    prot_cal_points(previous)

    had_results <- !is.null(prot_replicate_data())
    prot_reset_protein()

    showNotification(
      paste0(
        "Last calibration removal has been undone. ",
        if (had_results) "Protein concentrations must be recalculated." else ""
      ),
      type = "message"
    )
  })


  ## Protein concentration ---------------------------------------------------

  observeEvent(input$prot_calculate_protein, {

    if (is.null(prot_imported_smp())) {
      showNotification(
        "Import the data first.",
        type = "warning"
      )
      return()
    }

    if (length(prot_cal_points_all()) == 0) {
      showNotification(
        "Calculate the calibration curve first.",
        type = "warning"
      )
      return()
    }

    fits <- prot_cal_fits_all()
    bad <- names(fits)[!vapply(fits, function(f) isTRUE(f$ok), logical(1))]

    if (length(bad) > 0) {
      showNotification(
        paste0(
          curve_title("Calibration curve", bad[1], length(fits)), ": ",
          fits[[bad[1]]]$message
        ),
        type = "error",
        duration = 10
      )
      return()
    }

    tryCatch(
      {
        n_plates <- prot_imported_smp()$n_plates
        assignment <- curve_assignment(
          n_plates, as.integer(names(fits)), curve_choices(input, "prot_", n_plates)
        )

        result <- prot_calculate_protein_concentration(
          sample_long = prot_sample_rows(prot_imported_smp()$data_long),
          fit = fits,
          sample_table = prot_sample_table(),
          curve_for = assignment
        )

        prot_curve_used(assignment)
        prot_replicate_data(result$replicates)
        prot_replicate_history(list())
        prot_protein_info(result$info)

        showNotification(
          "Protein concentrations calculated successfully.",
          type = "message"
        )
      },
      error = function(e) {
        showNotification(e$message, type = "error", duration = 10)
      }
    )
  })

  output$prot_protein_info_text <- renderPrint({
    req(prot_protein_info())
    info <- prot_protein_info()

    cat("Calibration curve:\n")
    if (length(prot_cal_points_all()) > 1) {
      cat("  Curve used:", plate_value_text(info$curve), "\n")
    }
    cat("  Slope (a):", plate_value_text(info$slope, format_sig4), "a.u.\u00b7mL/mg\n")
    cat("  Intercept (b):", plate_value_text(info$intercept, format_sig4), "a.u.\n")
    cat("  R\u00b2:", plate_value_text(info$r2, format_sig4), "\n")
    cat(
      "  Calibration range (mg/mL):",
      if (is.list(info$min_conc) || is.list(info$max_conc)) {
        plate_value_text(
          setNames(
            Map(function(a, b) paste(a, "-", b), info$min_conc, info$max_conc),
            names(if (is.list(info$min_conc)) info$min_conc else info$max_conc)
          )
        )
      } else {
        paste(info$min_conc, "-", info$max_conc)
      },
      "\n"
    )
    cat("Samples:\n")
    cat("  Mean Blank absorbance:", plate_value_text(info$mean_blank, format_sig4), "a.u.\n")
    cat("  Blank source:", plate_value_text(info$blank_source))
  })

  output$prot_range_warning <- renderUI({
    req(prot_replicate_data())
    range_warning_ui(prot_replicate_data())
  })

  prot_mean_results <- reactive({
    req(prot_replicate_data())
    prot_create_mean_results(prot_replicate_data(), isTRUE(input$prot_include_outside))
  })

  # Mean protein concentrations shared with the other modules
  # (source "Proteins module of this session")
  prot_tab_means <- reactive({
    prot_means_for_normalisation(prot_replicate_data(), isTRUE(input$prot_include_outside))
  })

  output$prot_replicate_table <- renderDT({
    req(prot_replicate_data())

    # Mean_Blank_Absorbance (shown in the info box) is kept in the
    # stored data and in the Excel export, but not shown here.
    df <- prot_replicate_data() |>
      select(-Mean_Blank_Absorbance) |>
      flag_negative("Protein concentration (mg/mL)")

    datatable(
      format_table_sig4(df),
      selection = list(mode = "multiple"),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    ) |>
      style_status() |>
      style_negative(df)
  })

  output$prot_negative_warning <- renderUI({
    req(prot_replicate_data())
    negative_values_ui(prot_replicate_data(), "Protein concentration (mg/mL)", "protein concentration")
  })

  output$prot_mean_table <- renderDT({
    req(prot_mean_results())

    datatable(
      format_table_sig4(prot_mean_results() |> select(-`Dilution factor`)),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })


  ## Remove / undo technical replicates --------------------------------------

  observeEvent(input$prot_remove_replicates, {
    req(prot_replicate_data())

    selected <- input$prot_replicate_table_rows_selected

    if (length(selected) == 0) {
      showNotification(
        "Select at least one technical replicate row to remove.",
        type = "warning"
      )
      return()
    }

    current <- prot_replicate_data()
    remaining <- current[-selected, , drop = FALSE]

    if (nrow(remaining) == 0) {
      showNotification(
        "At least one technical replicate must remain.",
        type = "error"
      )
      return()
    }

    history <- prot_replicate_history()
    history[[length(history) + 1L]] <- current
    prot_replicate_history(history)

    prot_replicate_data(remaining)

    showNotification(
      paste0(
        "Selected technical replicates removed and mean results recalculated. ",
        "You can use 'Undo last removal' to restore the previous set."
      ),
      type = "message"
    )
  })

  observeEvent(input$prot_undo_replicates, {
    history <- prot_replicate_history()

    if (length(history) == 0) {
      showNotification(
        "There is no technical replicate removal to undo.",
        type = "warning"
      )
      return()
    }

    previous <- history[[length(history)]]
    prot_replicate_history(history[-length(history)])
    prot_replicate_data(previous)

    showNotification(
      "Last technical replicate removal has been undone and mean results recalculated.",
      type = "message"
    )
  })


  ## Excel export - Proteins -------------------------------------------------

  output$prot_download_results <- downloadHandler(

    filename = function() {
      paste0("BEATOX_Bradford_proteins_", Sys.Date(), ".xlsx")
    },

    content = function(file) {

      req(input$prot_export_sheets)

      wb <- createWorkbook()
      skipped <- character(0)

      add_sheet <- function(name, df) {
        addWorksheet(wb, name)
        writeData(wb, name, df)
      }

      if ("plate_smp" %in% input$prot_export_sheets) {
        add_plate_sheets(add_sheet, prot_smp$plates(), label = "Plate Layout")
      }

      if ("dilution" %in% input$prot_export_sheets) {
        if (nrow(prot_sample_table()) == 0) {
          skipped <- c(skipped, "Dilution Factors")
        } else {
          add_sheet("Dilution Factors", check_sample_table(prot_sample_table()))
        }
      }

      if ("clean_cal" %in% input$prot_export_sheets) {
        if (is.null(prot_imported_cal())) {
          skipped <- c(skipped, "Clean Data - Calibration")
        } else {
          add_sheet(
            "Clean Data - Calibration",
            round_numeric(prot_imported_cal()$data_long)
          )
        }
      }

      if ("clean_smp" %in% input$prot_export_sheets) {
        if (is.null(prot_imported_smp())) {
          skipped <- c(skipped, "Clean Data - All Wells")
        } else {
          add_sheet(
            "Clean Data - All Wells",
            round_numeric(prot_imported_smp()$data_long)
          )
        }
      }

      fits <- prot_cal_fits_all()
      fit_ok <- length(fits) > 0 && all(vapply(fits, function(f) isTRUE(f$ok), logical(1)))

      if ("cal_params" %in% input$prot_export_sheets) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Curve")
        } else {
          add_sheet("Calibration Curve", prot_cal_params_table(fits, prot_curve_used()))
        }
      }

      if ("cal_points" %in% input$prot_export_sheets) {
        if (!fit_ok) {
          skipped <- c(skipped, "Calibration Wells")
        } else {
          add_sheet("Calibration Wells", round_numeric(prot_cal_points_table(fits)))
        }
      }

      if ("replicate" %in% input$prot_export_sheets) {
        if (is.null(prot_replicate_data())) {
          skipped <- c(skipped, "Technical Replicates")
        } else {
          add_sheet("Technical Replicates", round_numeric(prot_replicate_data()))
        }
      }

      if ("mean" %in% input$prot_export_sheets) {
        if (is.null(prot_replicate_data())) {
          skipped <- c(skipped, "Mean Results")
        } else {
          add_sheet(
            "Mean Results",
            round_numeric(prot_mean_results())
          )
        }
      }

      if ("parameters" %in% input$prot_export_sheets) {
        add_sheet(
          "Analysis Parameters",
          flag_defaults(data.frame(
            Parameter = c(
              "Method",
              "R\u00b2 threshold",
              "R\u00b2 acceptance rule",
              "Blank wells included in the regression",
              "a.u."
            ),
            Value = c(
              paste0("Bradford, 1976 - https://doi.org/", REF_DOI[["bradford"]]),
              as.character(input$prot_r2_threshold),
              "R\u00b2 >= threshold",
              ifelse(isTRUE(input$prot_include_blank), "Yes", "No"),
              AU_NOTE
            ),
            stringsAsFactors = FALSE
          ), list("R\u00b2 threshold" = DEFAULT_R2_THRESHOLD, "Blank wells included in the regression" = "No"))
        )
      }

      # Figure of the calibration curve (image), added after the column
      # widths: to the right of the table of the sheet "Calibration
      # Wells" (or "Calibration Curve"), otherwise on its own sheet
      want_figure <- "cal_figure" %in% input$prot_export_sheets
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
        setColWidths(
          wb,
          sheet = sheet_name,
          cols = 1:20,
          widths = "auto"
        )
      }

      if (figure_ok) {
        draws <- lapply(names(fits), function(p) {
          force(p)
          function() prot_plot_calibration(
            fits[[p]], main = curve_title("Bradford calibration curve", p, length(fits))
          )
        })
        add_calibration_figure(wb, draws, placements = list(
          "Calibration Wells" = ncol(prot_cal_points_table(fits)),
          "Calibration Curve" = ncol(prot_cal_params_table(fits))
        ))
      }

      saveWorkbook(
        wb,
        file,
        overwrite = TRUE
      )
    }
  )

  # Example mode: layouts, sample table and files already loaded (plate 1:
  # standards of the calibration curve; plates 2-4: samples)
  if (!is.null(ex)) isolate({
    ex_layouts <- c(ex$cal_layout, ex$smp_layouts)
    ex_files <- c(ex$cal_file, ex$smp_files)
    prot_smp$set_plates(lapply(ex_layouts, example_layout))
    prot_smp$validate()
    prot_imported_smp(import_samples_plates(
      prot_smp, lapply(ex_files, beatox_example_file),
      function(f, l) prot_import_endpoint(file = f, plate_long = l),
      label = "Data file"
    ))
    prot_import_snapshot(list(
      files = list(plates = ex_files),
      layouts = prot_smp$plates()
    ))
  })

  # Settings of the current results, for the R code module
  log_register(log, "proteins", function() {
    reps <- prot_replicate_data()
    snap <- prot_import_snapshot()
    if (is.null(reps) || is.null(snap)) return(NULL)
    points <- prot_cal_points_all()
    history <- prot_cal_history_all()
    c(snap, list(
      sample_table = prot_sample_table(),
      # curve of each plate: only needed with several curves
      curve_for = if (length(points) > 1) prot_curve_used() else NULL,
      include_blank = isTRUE(input$prot_include_blank),
      removed_calibration_wells = unlist(lapply(names(points), function(p) {
        removed_from_history(history[[p]], points[[p]])
      })),
      removed_wells = removed_from_history(prot_replicate_history(), reps),
      include_outside = isTRUE(input$prot_include_outside)
    ))
  })

  # Mean protein concentrations shared with the other modules
  prot_tab_means
}
