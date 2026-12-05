# Server - AChE activity (Shiny module "ache") =============================
# id        : module id ("ache")
# tab_means : reactive with the mean protein concentrations of
# the Proteins module (NULL if not calculated)
# Settings of the assay: ACHE_ASSAY (fct_ache.R).

ache_module_server <- function(id = "ache", tab_means, example = FALSE, log = NULL) {

  moduleServer(id, function(input, output, session) {

    cfg <- ACHE_ASSAY
    assay <- "AChE"
    ex <- if (isTRUE(example)) EXAMPLE_SETTINGS$AChE else NULL
    activity_col <- paste0(assay, " activity (", cfg$activity_unit, ")")

    ## Reactive storage --------------------------------------------------------

    # Plate(s): layouts, validation, status (see utils_plates.R)
    smp <- samples_plates_server(
      input, output, session, "", "plate_table", "validate_plate", "plate_status",
      enz_validate_plate, enz_print_plate_status,
      n_default = if (is.null(ex)) 1L else length(ex$smp_layouts),
      module_key = "AChE"
    )
    plate_validation <- smp$validation
    imported_data <- reactiveVal(NULL)
    # Files and layouts used for the import (R code module)
    import_snapshot <- reactiveVal(NULL)

    regression_data <- reactiveVal(NULL)
    regression_history <- reactiveVal(list())
    regression_parameters <- reactiveVal(NULL)

    replicate_data <- reactiveVal(NULL)
    replicate_history <- reactiveVal(list())
    activity_parameters <- reactiveVal(NULL)

    specific_data <- reactiveVal(NULL)
    specific_status <- reactiveVal(NULL)
    specific_source <- reactiveVal(NULL)

    reset_specific <- function() {
      specific_data(NULL)
      specific_status(NULL)
      specific_source(NULL)
    }

    reset_activity <- function() {
      replicate_data(NULL)
      replicate_history(list())
      activity_parameters(NULL)
      reset_specific()
    }

    reset_regression <- function() {
      regression_data(NULL)
      regression_history(list())
      regression_parameters(NULL)
      reset_activity()
    }

    blank_data <- reactive({
      req(regression_data())
      tryCatch(
        enz_calculate_blank_correction(regression_data()),
        error = function(e) NULL
      )
    })


    ## Tab 01 - plate layout --------------------------------------------------


    ## Tab 01 - sample table (sample volumes, dilution factors) ---------------

    sample_table <- sample_table_server(
      input,
      output,
      prefix = "",
      ids_reactive = reactive(enz_sample_ids(smp$long())),
      with_volume = TRUE,
      initial = if (!is.null(ex)) example_initial_table(ex$smp_layouts, enz_sample_ids, ex$dilution, ex$volume),
      on_change = function() {
        if (!is.null(replicate_data())) {
          reset_activity()
          showNotification(
            paste0(
              "Sample volumes or dilution factors changed: ", assay,
              " activities must be recalculated (tab 03. Enzyme Activity)."
            ),
            type = "warning"
          )
        }
      }
    )

    output$sample_table_preview <- renderTable({
      df <- sample_table()
      validate(need(nrow(df) > 0, "Enter the sample names on the plate (tab 01. Plate Layout) first."))
      check_sample_table(df)
    })
    outputOptions(output, "sample_table_preview", suspendWhenHidden = FALSE)


    ## Tab 02 - data import ---------------------------------------------------

    observeEvent(input$import_data, {

      files <- samples_file_paths(input, "", "varioskan_file")
      if (any(vapply(files[seq_len(smp$n())], is.null, logical(1)))) {
        showNotification("Upload one data file per plate first.", type = "warning")
        return()
      }

      # Plate layouts read in the data files (tab 01 skipped)
      if (layout_from_files(input)) {
        ok <- tryCatch(
          {
            smp$from_files(files, "Data file")
            TRUE
          },
          error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 15)
            FALSE
          }
        )
        if (!ok) return()
      }

      if (is.null(plate_validation())) {
        showNotification(
          "Validate the plate layout (tab 01. Plate Layout) before importing the data.",
          type = "warning"
        )
        return()
      }

      tryCatch(
        {
          result <- import_samples_plates(
            smp, files,
            function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
            label = "Data file"
          )

          imported_data(result)
          import_snapshot(list(
            files = samples_file_names(input, "", "varioskan_file", smp$n()),
            layouts = smp$plates()
          ))
          reset_regression()

          showNotification(
            paste0(
              "Data imported successfully.",
              if (layout_from_files(input)) LAYOUT_FROM_FILES_NOTE else ""
            ),
            type = "message",
            duration = if (layout_from_files(input)) 10 else 5
          )
        },
        error = function(e) {
          showNotification(e$message, type = "error", duration = 10)
        }
      )
    })

    output$parameter_check <- renderTable({
      req(imported_data())
      x <- imported_data()
      data.frame(
        Parameter = c(
          "Time column",
          "Wells used (assigned in the layout)",
          "Kinetic time points",
          "Time unit conversion"
        ),
        Status = c(
          "Detected: avg. time [s]",
          paste0(length(x$measured_wells), " wells"),
          paste0(length(unique(x$data_long$Time_min)), " points"),
          "s \u2192 min"
        ),
        stringsAsFactors = FALSE
      )
    })

    output$import_summary <- renderTable({
      req(imported_data())
      x <- imported_data()
      info <- function(r) c(
        r$sheet,
        as.character(r$header_row),
        as.character(length(r$measured_wells)),
        as.character(length(unique(r$data_long$Time_min)))
      )
      out <- data.frame(
        Parameter = c(
          "Sheet",
          "Detected header row",
          "Wells used (assigned in the layout)",
          "Number of kinetic time points"
        ),
        stringsAsFactors = FALSE
      )
      labels <- if (x$n_plates == 1) "Value" else paste("Plate", seq_len(x$n_plates))
      for (k in seq_along(x$per_plate)) out[[labels[k]]] <- info(x$per_plate[[k]])
      out
    })

    output$well_check <- renderText({
      req(imported_data())
      x <- imported_data()
      msg <- "All wells assigned in the plate layout were found in the data file."
      if (length(x$ignored_wells) > 0) {
        msg <- paste0(
          msg,
          " Wells present in the file but not in the layout were ignored (",
          paste(x$ignored_wells, collapse = ", "), ")."
        )
      }
      msg
    })

    output$clean_long_table <- renderDT({
      req(imported_data())
      datatable(
        format_table_sig4(imported_data()$data_long),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })

    output$clean_wide_table <- renderDT({
      req(imported_data())
      datatable(
        format_table_sig4(imported_data()$data_wide),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })

    output$download_clean_long <- downloadHandler(
      filename = function() paste0("BEATOX_", assay, "_clean_data_long_", Sys.Date(), ".xlsx"),
      content = function(file) {
        req(imported_data())
        openxlsx::write.xlsx(round_numeric(imported_data()$data_long), file)
      }
    )

    output$download_clean_wide <- downloadHandler(
      filename = function() paste0("BEATOX_", assay, "_clean_data_wide_", Sys.Date(), ".xlsx"),
      content = function(file) {
        req(imported_data())
        openxlsx::write.xlsx(round_numeric(imported_data()$data_wide), file)
      }
    )


    ## Tab 03 - linear regression -------------------------------------------

    observeEvent(input$run_regression, {

      if (is.null(imported_data())) {
        showNotification("Import the data first (tab 02. Data Import).", type = "warning")
        return()
      }

      tryCatch(
        {
          result <- enz_calculate_regression(
            data_long = imported_data()$data_long,
            r2_threshold = input$r2_threshold,
            min_points = input$min_points,
            window_start = input$window_start,
            window_end = input$window_end,
            automatic = isTRUE(input$automatic)
          )

          # The blank correction needs at least one Blank slope
          enz_calculate_blank_correction(result)

          regression_data(result)
          regression_parameters(list(
            window_start = input$window_start,
            window_end = input$window_end,
            automatic = isTRUE(input$automatic),
            min_points = as.integer(round(input$min_points))
          ))
          regression_history(list())
          reset_activity()

          short <- result$Well[result$N == 0]
          if (length(short) > 0) {
            showNotification(
              paste0(
                "Not enough points in the regression window for: ", paste(short, collapse = ", "),
                " (minimum ", input$min_points, " points)."
              ),
              type = "warning", duration = 10
            )
          } else {
            showNotification("Linear regression completed.", type = "message")
          }
        },
        error = function(e) {
          showNotification(e$message, type = "error", duration = 10)
        }
      )
    })

    regression_display <- reactive({
      req(regression_data())
      regression_data() |>
        mutate(R2_OK = kinetic_r2_ok(R2, SampleID, Slope, input$r2_threshold)) |>
        select(Well, SampleID, Slope, R2, R2_OK, N, Start_min, End_min)
    })

    output$regression_table <- renderDT({
      r2_datatable(regression_display())
    })

    output$r2_warning <- renderUI({
      df <- regression_display()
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
    })

    observeEvent(input$remove_regression_wells, {
      req(regression_data())

      rows <- input$regression_table_rows_selected

      if (length(rows) == 0) {
        showNotification("Select at least one well to remove.", type = "warning")
        return()
      }

      current <- regression_data()
      wells <- regression_display()$Well[rows]
      remaining <- current[!current$Well %in% wells, , drop = FALSE]

      problem <- tryCatch(
        {
          enz_calculate_blank_correction(remaining)
          if (!any(remaining$SampleID != "Blank")) {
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

      history <- regression_history()
      history[[length(history) + 1L]] <- current
      regression_history(history)

      regression_data(remaining)
      reset_activity()

      showNotification(
        "Selected wells removed. You can use 'Undo last removal' to restore the previous set.",
        type = "message"
      )
    })

    observeEvent(input$undo_regression_wells, {
      history <- regression_history()

      if (length(history) == 0) {
        showNotification("There is no regression removal to undo.", type = "warning")
        return()
      }

      regression_data(history[[length(history)]])
      regression_history(history[-length(history)])
      reset_activity()

      showNotification("Last regression removal has been undone.", type = "message")
    })


    kinetic_view_server(
      input, output, session, "", "kinetic",
      choices = reactive(kinetic_well_choices(imported_data()$data_long)),
      table_id = "regression_table",
      rows = reactive(regression_display()$Well),
      draw = function(well) enz_plot_kinetic(imported_data()$data_long, regression_data(), well, cfg$wavelength)
    )


    ## Tab 03 - blank correction --------------------------------------------

    output$mean_blank_slope <- renderPrint({
      req(regression_data())
      bd <- blank_data()
      if (is.null(bd)) {
        cat("The blank correction could not be calculated (no valid Blank slope).")
        return(invisible(NULL))
      }
      cat(
        "Mean Blank slope:",
        enz_blank_slope_text(bd),
        "a.u./min (subtracted from every sample slope of the same plate)"
      )
    })

    output$blank_table <- renderDT({
      bd <- blank_data()
      req(bd)
      datatable(
        format_table_sig4(
          bd |> select(Well, SampleID, Slope, R2, N, Corrected_Slope),
          integer_columns = "N"
        ),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })


    ## Tab 03 - activity, technical replicates, means ---------------------

    observeEvent(input$calculate_activity, {

      if (is.null(regression_data())) {
        showNotification("Run the linear regression first (tab 03. Enzyme Activity).", type = "warning")
        return()
      }

      bd <- blank_data()

      if (is.null(bd)) {
        showNotification(
          "The blank correction could not be calculated: at least one Blank well with a valid slope is required.",
          type = "error",
          duration = 10
        )
        return()
      }

      tryCatch(
        {
          activity <- enz_calculate_enzyme_activity(
            blank_data = bd,
            total_volume_uL = input$total_volume,
            extinction_coefficient_mM_inv_cm_inv = input$extinction_coefficient,
            optical_path_cm = input$optical_path,
            sample_table = sample_table(),
            assay_name = assay
          )

          replicate_data(
            enz_create_replicate_results(activity, assay, input$r2_threshold)
          )
          replicate_history(list())
          activity_parameters(
            list(
              total_volume = input$total_volume,
              epsilon = input$extinction_coefficient,
              path = input$optical_path,
              mean_blank_slope = enz_blank_slope_text(bd)
            )
          )
          reset_specific()

          showNotification(paste0(assay, " activities calculated successfully."), type = "message")
        },
        error = function(e) {
          showNotification(e$message, type = "error", duration = 10)
        }
      )
    })

    observeEvent(
      list(input$total_volume, input$extinction_coefficient, input$optical_path),
      {
        if (!is.null(replicate_data())) {
          reset_activity()
          showNotification(
            paste0(
              "Calculation parameters changed: ", assay,
              " activities must be recalculated (tab 03. Enzyme Activity)."
            ),
            type = "warning"
          )
        }
      },
      ignoreInit = TRUE
    )

    replicate_display <- reactive({
      req(replicate_data())
      replicate_data() |>
        mutate(R2_OK = kinetic_r2_ok(R2, SampleID, Slope, input$r2_threshold))
    })

    activity_col <- paste0(assay, " activity (", enz_activity_unit(assay), ")")

    output$replicate_table <- renderDT({
      df <- flag_negative(replicate_display(), activity_col)
      r2_datatable(df) |> style_negative(df)
    })

    output$negative_warning <- renderUI({
      req(replicate_data())
      negative_values_ui(replicate_data(), activity_col, "activity")
    })

    mean_results <- reactive({
      req(replicate_data())
      enz_create_mean_results(replicate_data(), assay)
    })

    output$mean_table <- renderDT({
      datatable(
        format_table_sig4(mean_results()),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })

    observeEvent(input$remove_replicates, {
      req(replicate_data())

      rows <- input$replicate_table_rows_selected

      if (length(rows) == 0) {
        showNotification("Select at least one technical replicate row to remove.", type = "warning")
        return()
      }

      current <- replicate_data()
      wells <- replicate_display()$Well[rows]
      remaining <- current[!current$Well %in% wells, , drop = FALSE]

      if (nrow(remaining) == 0) {
        showNotification("At least one technical replicate must remain.", type = "error")
        return()
      }

      history <- replicate_history()
      history[[length(history) + 1L]] <- current
      replicate_history(history)

      replicate_data(remaining)
      reset_specific()

      showNotification(
        paste0(
          "Selected technical replicates removed and mean results recalculated. ",
          "You can use 'Undo last removal' to restore the previous set."
        ),
        type = "message"
      )
    })

    observeEvent(input$undo_replicates, {
      history <- replicate_history()

      if (length(history) == 0) {
        showNotification("There is no technical replicate removal to undo.", type = "warning")
        return()
      }

      replicate_data(history[[length(history)]])
      replicate_history(history[-length(history)])
      reset_specific()

      showNotification(
        "Last technical replicate removal has been undone and mean results recalculated.",
        type = "message"
      )
    })


    ## Tab 04 - specific activity ---------------------------------------------

    protein_source <- protein_source_server(input, output, "", tab_means)

    observeEvent(input$calculate_specific_activity, {

      if (is.null(replicate_data())) {
        specific_status(
          list(type = "warning", text = paste0("Calculate the ", assay, " activity first (tab 03. Enzyme Activity)."))
        )
        specific_data(NULL)
        return()
      }

      source <- protein_source()

      if (!isTRUE(source$ok)) {
        specific_status(list(type = "warning", text = source$message))
        specific_data(NULL)
        return()
      }

      attached <- enz_calculate_specific_activity(mean_results(), source, assay)

      specific_data(attached$data)
      specific_source(source$label)
      specific_status(protein_status_message(attached, source, "Specific activity"))
    })

    output$specific_activity_message <- renderUI({
      status <- specific_status()
      req(status)
      div(
        class = if (status$type == "success") "success-text" else "warning-text",
        status$text
      )
    })

    output$specific_activity_table <- renderDT({
      req(specific_data())
      datatable(
        format_table_sig4(specific_data()),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
    })


    ## Tab 05 - Excel export --------------------------------------------------

    output$download_results <- downloadHandler(

      filename = function() {
        paste0("BEATOX_", assay, "_activity_", Sys.Date(), ".xlsx")
      },

      content = function(file) {

        sel <- input$export_sheets
        wb <- createWorkbook()
        skipped <- character(0)

        add_sheet <- function(name, df) {
          addWorksheet(wb, name)
          writeData(wb, name, df)
        }

        if ("plate" %in% sel) {
          add_plate_sheets(add_sheet, smp$plates(), "Plate Layout")
        }

        if ("sample_table" %in% sel) {
          if (nrow(sample_table()) == 0) {
            skipped <- c(skipped, "Sample Table")
          } else {
            add_sheet("Sample Table", check_sample_table(sample_table()))
          }
        }

        if ("clean_long" %in% sel) {
          if (is.null(imported_data())) {
            skipped <- c(skipped, "Clean Data - Long")
          } else {
            add_sheet("Clean Data - Long", round_numeric(imported_data()$data_long))
          }
        }

        if ("clean_wide" %in% sel) {
          if (is.null(imported_data())) {
            skipped <- c(skipped, "Clean Data - Wide")
          } else {
            add_sheet("Clean Data - Wide", round_numeric(imported_data()$data_wide))
          }
        }

        if ("regression" %in% sel) {
          if (is.null(regression_data())) {
            skipped <- c(skipped, "Linear Regression")
          } else {
            add_sheet(
              "Linear Regression",
              round_numeric(
                regression_data() |>
                  mutate(R2_OK = kinetic_r2_ok(R2, SampleID, Slope, input$r2_threshold))
              )
            )
          }
        }

        if ("blank" %in% sel) {
          bd <- if (is.null(regression_data())) NULL else blank_data()
          if (is.null(bd)) {
            skipped <- c(skipped, "Blank Correction")
          } else {
            add_sheet("Blank Correction", round_numeric(bd))
          }
        }

        if ("replicate" %in% sel) {
          if (is.null(replicate_data())) {
            skipped <- c(skipped, "Technical Replicates")
          } else {
            add_sheet(
              "Technical Replicates",
              round_numeric(
                replicate_data() |>
                  mutate(R2_OK = kinetic_r2_ok(R2, SampleID, Slope, input$r2_threshold))
              )
            )
          }
        }

        if ("mean" %in% sel) {
          if (is.null(replicate_data())) {
            skipped <- c(skipped, "Mean Results")
          } else {
            add_sheet("Mean Results", round_numeric(enz_create_mean_results(replicate_data(), assay)))
          }
        }

        if ("specific" %in% sel) {
          if (is.null(specific_data())) {
            skipped <- c(skipped, "Specific Activity")
          } else {
            add_sheet("Specific Activity", round_numeric(specific_data()))
          }
        }

        if ("parameters" %in% sel) {
          prm <- activity_parameters()
          rp <- regression_parameters()
          used <- function(x, digits = 4) {
            if (is.null(prm)) "not calculated" else as.character(signif(x, digits))
          }
          add_sheet(
            "Analysis Parameters",
            flag_defaults(data.frame(
              Parameter = c(
                "Assay",
                "Method",
                "Regression window",
                "Automatic selection of the most linear part of the window",
                "Minimum regression points",
                "R\u00b2 threshold (individual well regressions)",
                "R\u00b2 acceptance rule",
                "Total reaction volume",
                "Molar extinction coefficient",
                "Optical path",
                "Mean Blank slope",
                "a.u."
              ),
              Value = c(
                assay,
                paste0(cfg$reference, " - https://doi.org/", REF_DOI[[cfg$ref_key]]),
                if (is.null(rp)) "not calculated" else paste0(rp$window_start, " - ", rp$window_end),
                if (is.null(rp)) "not calculated" else if (rp$automatic) "Yes" else "No",
                if (is.null(rp)) "not calculated" else as.character(rp$min_points),
                as.character(input$r2_threshold),
                "R\u00b2 >= threshold (not applied to the Blank)",
                used(prm$total_volume),
                used(prm$epsilon),
                used(prm$path),
                if (is.null(prm)) "not calculated" else prm$mean_blank_slope,
                AU_NOTE
              ),
              Unit = c(
                "", "", "min", "", "points", "", "", "\u00b5L", "mM\u207b\u00b9\u00b7cm\u207b\u00b9", "cm", "a.u./min", ""
              ),
              stringsAsFactors = FALSE
            ), list("Regression window" = c(cfg$window_start, cfg$window_end), "Automatic selection of the most linear part of the window" = "No", "Minimum regression points" = MIN_REGRESSION_POINTS, "R\u00b2 threshold (individual well regressions)" = DEFAULT_R2_THRESHOLD, "Total reaction volume" = cfg$total_volume, "Molar extinction coefficient" = cfg$epsilon, "Optical path" = cfg$path))
          )
        }

        if (length(skipped) > 0 || length(names(wb)) == 0) {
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

        saveWorkbook(wb, file, overwrite = TRUE)
      }
    )

    # Example mode: layouts, sample table and files already loaded
    if (!is.null(ex)) isolate({
      smp$set_plates(lapply(ex$smp_layouts, example_layout))
      smp$validate()
      imported_data(import_samples_plates(
        smp, lapply(ex$smp_files, beatox_example_file),
        function(f, l) enz_import_varioskan(file = f, plate_long = l, ignore_extra_wells = TRUE),
        label = "Data file"
      ))
      import_snapshot(list(files = ex$smp_files, layouts = smp$plates()))
    })

    # Settings of the current results, for the R code module
    log_register(log, cfg$id, function() {
      reps <- replicate_data()
      snap <- import_snapshot()
      params <- activity_parameters()
      if (is.null(reps) || is.null(snap) || is.null(params)) return(NULL)
      c(snap, list(
        assay = assay,
        reference = cfg$reference,
        sample_table = sample_table(),
        r2_threshold = input$r2_threshold,
        min_points = regression_parameters()$min_points,
        window_start = regression_parameters()$window_start,
        window_end = regression_parameters()$window_end,
        automatic = regression_parameters()$automatic,
        removed_regression_wells = removed_from_history(regression_history(), regression_data()),
        epsilon = params$epsilon,
        total_volume = params$total_volume,
        optical_path = params$path,
        removed_wells = removed_from_history(replicate_history(), reps),
        proteins = protein_source_state(input, "", !is.null(specific_data()))
      ))
    })
  })
}
