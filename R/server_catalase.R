# Server - Catalase activity (Shiny module "cat") ==========================
# id        : module id ("cat")
# tab_means : reactive with the mean protein concentrations of the
#             Proteins module (NULL if not calculated)

cat_module_server <- function(id, tab_means, example = FALSE, log = NULL) {

  moduleServer(id, function(input, output, session) {

    ex <- if (isTRUE(example)) EXAMPLE_SETTINGS$catalase else NULL

    ## Reactive storage --------------------------------------------------------

    imported_data <- reactiveVal(NULL)
    import_snapshot <- reactiveVal(NULL)   # files used for the import (R code)
    measurements <- reactiveVal(NULL)      # measurement table
    table_tick <- reactiveVal(0)           # forces a new rendering of the table

    regression_data <- reactiveVal(NULL)
    regression_history <- reactiveVal(list())
    regression_settings <- reactiveVal(NULL)

    replicate_data <- reactiveVal(NULL)
    replicate_history <- reactiveVal(list())
    activity_parameters <- reactiveVal(NULL)

    specific_data <- reactiveVal(NULL)
    specific_status <- reactiveVal(NULL)

    reset_specific <- function() {
      specific_data(NULL)
      specific_status(NULL)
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
      regression_settings(NULL)
      reset_activity()
    }

    # SampleIDs of the regression follow the measurement table
    regression_current <- reactive({
      r <- regression_data()
      req(r)
      tab <- measurements()
      if (!is.null(tab)) {
        i <- match(r$Measurement, tab$Measurement)
        r$SampleID[!is.na(i)] <- clean_text(tab$SampleID[i[!is.na(i)]])
      }
      r$R2_OK <- kinetic_r2_ok(r$R2, r$SampleID, r$Slope, input$r2_threshold)
      r
    })

    blank_data <- reactive({
      tryCatch(cat_blank_correction(regression_current()), error = function(e) NULL)
    })


    ## Tab 01 - data import ---------------------------------------------------

    sheets <- reactive({
      f <- input$combined_file
      if (is.null(f) || !tolower(tools::file_ext(f$name)) %in% c("xlsx", "xls")) return(NULL)
      tryCatch(readxl::excel_sheets(f$datapath), error = function(e) NULL)
    })

    output$sheet_ui <- renderUI({
      s <- sheets()
      if (length(s) <= 1) return(NULL)
      selectInput(session$ns("sheet"), "Sheet", choices = s, selected = s[1])
    })

    set_imported <- function(result, snapshot) {
      imported_data(result)
      import_snapshot(snapshot)
      measurements(cat_merge_measurement_table(measurements(), result$measurements, CAT_DEFAULTS$sample_volume))
      table_tick(table_tick() + 1)
      reset_regression()
    }

    observeEvent(input$import_data, {
      type <- input$import_type
      f <- if (type == "combined") input$combined_file else input$files
      if (is.null(f) || nrow(f) == 0) {
        showNotification(
          if (type == "combined") "Select the file with all the kinetics first." else "Select the kinetic files first.",
          type = "warning"
        )
        return()
      }
      tryCatch(
        {
          if (type == "combined") {
            sheet <- if (length(sheets()) > 1) input$sheet else NULL
            result <- cat_import_combined(f$datapath[1], sheet = sheet, file_name = f$name[1])
            snapshot <- list(type = "combined", files = f$name[1], sheet = sheet)
          } else {
            names <- basename(f$name)
            result <- cat_import_files(f$datapath, names)
            snapshot <- list(type = "files", files = setdiff(names, result$ignored), sheet = NULL)
          }
          set_imported(result, snapshot)
          showNotification(
            paste0("Data imported successfully: ", length(result$measurements), " measurements."),
            type = "message"
          )
        },
        error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10)
      )
    })

    output$import_summary <- renderTable({
      x <- imported_data()
      req(x)
      data.frame(
        Parameter = c(
          "Source", "Measurements", "Kinetic time points per measurement",
          "Time range", "Time unit conversion"
        ),
        Value = c(
          if (x$source == "combined") {
            paste0("Single file: ", x$files, if (!is.null(x$sheet)) paste0(" (sheet ", x$sheet, ")"))
          } else {
            paste0(length(x$files), " files (one per measurement)")
          },
          as.character(length(x$measurements)),
          if (length(unique(x$n_points)) == 1) as.character(x$n_points[1]) else paste0(min(x$n_points), " to ", max(x$n_points)),
          paste0(format(round(min(x$data_long$Time_min), 3)), " to ", format(round(max(x$data_long$Time_min), 3)), " min"),
          "s \u2192 min"
        ),
        stringsAsFactors = FALSE
      )
    })

    output$import_notes <- renderUI({
      x <- imported_data()
      req(x)
      notes <- list()
      if (length(x$ignored) > 0) {
        notes <- c(notes, list(p(
          class = "warning-text",
          "Files ignored (not .csv, .txt, .xlsx or .xls): ", paste(x$ignored, collapse = ", "), span(".", .noWS = "before")
        )))
      }
      short <- x$measurements[x$n_points < max(x$n_points)]
      if (length(short) > 0) {
        notes <- c(notes, list(p(
          class = "warning-text",
          "Measurements with fewer time points than the others (missing values): ",
          paste(short, collapse = ", "), span(".", .noWS = "before")
        )))
      }
      tagList(notes)
    })

    # Measurement table (SampleID, volume, dilution factor)
    output$measurement_table <- renderRHandsontable({
      table_tick()
      df <- isolate(measurements())
      req(df, nrow(df) > 0)
      rhandsontable(df, rowHeaders = NULL, height = min(800, 40 + 24 * (nrow(df) + 1))) |>
        hot_table(stretchH = "all", overflow = "visible") |>
        hot_col("Measurement", readOnly = TRUE) |>
        hot_col("SampleID", type = "text") |>
        hot_col("Sample_volume_uL", type = "numeric", format = "0.[00]") |>
        hot_col("Dilution_factor", type = "text")
    })

    observeEvent(input$measurement_table, {
      df <- hot_to_r(input$measurement_table)
      cur <- measurements()
      if (is.null(df) || is.null(cur)) return()
      if (nrow(df) > nrow(cur)) {
        df <- df[seq_len(nrow(cur)), , drop = FALSE]
        on.exit(table_tick(isolate(table_tick()) + 1), add = TRUE)
      }
      if (!identical(as.character(df$Measurement), cur$Measurement)) return()
      new <- cur
      new$SampleID <- as.character(df$SampleID)
      new$SampleID[is.na(new$SampleID)] <- ""
      new$Sample_volume_uL <- to_numeric(df$Sample_volume_uL)
      new$Dilution_factor <- as.character(df$Dilution_factor)
      new$Dilution_factor[is.na(new$Dilution_factor)] <- ""
      if (identical(new, cur)) return()
      measurements(new)
      if (!is.null(replicate_data())) {
        reset_activity()
        showNotification(
          "Measurement table changed: catalase activities must be recalculated (tab 02. Enzyme Activity).",
          type = "warning"
        )
      }
    })

    observeEvent(input$total_volume, {
      if (!is.null(replicate_data())) {
        reset_activity()
        showNotification("Final volume changed: catalase activities must be recalculated (tab 02. Enzyme Activity).", type = "warning")
      }
    }, ignoreInit = TRUE)

    measurement_check <- reactive({
      req(measurements())
      cat_check_measurement_table(measurements(), input$total_volume)
    })

    output$measurement_message <- renderUI({
      chk <- measurement_check()
      bad <- chk[chk$Status != "OK", , drop = FALSE]
      msgs <- list()
      if (nrow(bad) > 0) {
        msgs <- c(msgs, list(div(
          class = "warning-text",
          "Invalid entries: ", paste0(bad$Measurement, " (", bad$Status, ")", collapse = ", "), span(".", .noWS = "before")
        )))
      }
      if (!any(chk$SampleID %in% "Blank")) {
        msgs <- c(msgs, list(div(
          class = "warning-text",
          "No measurement has the SampleID 'Blank': at least one Blank is required for the blank correction."
        )))
      }
      if (length(msgs) == 0) {
        n_blank <- sum(chk$SampleID == "Blank")
        n_smp <- length(unique(chk$SampleID[chk$SampleID != "Blank"]))
        msgs <- list(div(
          class = "success-text",
          paste0(
            "All entries are valid: ", n_blank, " Blank measurement(s), ", n_smp,
            " sample(s), ", sum(chk$SampleID != "Blank"), " sample measurement(s)."
          )
        ))
      }
      tagList(msgs)
    })

    output$measurement_preview <- renderTable({
      validate(need(!is.null(measurements()), "Import the data first (tab 01. Data Import)."))
      integerize_whole(measurement_check())
    })
    outputOptions(output, "measurement_preview", suspendWhenHidden = FALSE)

    output$clean_long_table <- renderDT({
      req(imported_data())
      datatable(format_table_sig4(imported_data()$data_long), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
    })

    output$clean_wide_table <- renderDT({
      req(imported_data())
      datatable(format_table_sig4(imported_data()$data_wide), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
    })

    output$download_clean_long <- downloadHandler(
      filename = function() paste0("BEATOX_CAT_clean_data_long_", Sys.Date(), ".xlsx"),
      content = function(file) {
        req(imported_data())
        openxlsx::write.xlsx(round_numeric(imported_data()$data_long), file)
      }
    )

    output$download_clean_wide <- downloadHandler(
      filename = function() paste0("BEATOX_CAT_clean_data_wide_", Sys.Date(), ".xlsx"),
      content = function(file) {
        req(imported_data())
        openxlsx::write.xlsx(round_numeric(imported_data()$data_wide), file)
      }
    )


    ## Tab 02 - linear regression -------------------------------------------

    observeEvent(input$run_regression, {
      if (is.null(imported_data())) {
        showNotification("Import the data first (tab 01. Data Import).", type = "warning")
        return()
      }
      mp <- input$min_points
      if (is.null(mp) || is.na(mp) || mp < 3 || abs(mp - round(mp)) > 1e-9) {
        showNotification("The minimum number of points must be a whole number of at least 3.", type = "error")
        return()
      }
      tryCatch(
        {
          result <- cat_calculate_regression(
            imported_data()$data_long, measurements(),
            window_start = input$window_start, window_end = input$window_end,
            automatic = isTRUE(input$automatic),
            min_points = mp, r2_threshold = input$r2_threshold
          )
          short <- result$Measurement[result$N == 0]
          regression_data(result)
          regression_history(list())
          regression_settings(list(window_start = input$window_start, window_end = input$window_end, automatic = isTRUE(input$automatic), min_points = as.integer(round(mp))))
          reset_activity()
          if (length(short) > 0) {
            showNotification(
              paste0(
                "Not enough points in the regression window for: ", paste(short, collapse = ", "),
                " (minimum ", mp, " points)."
              ),
              type = "warning", duration = 10
            )
          } else {
            showNotification("Linear regression completed.", type = "message")
          }
        },
        error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10)
      )
    })

    regression_display <- reactive({
      regression_current()
    })

    output$regression_table <- renderDT({
      df <- regression_display()
      r2_datatable(df, selection = "multiple") |>
        DT::formatStyle(
          "Initial_Abs",
          backgroundColor = DT::styleInterval(CAT_INITIAL_ABS_RANGE + c(-1e-9, 1e-9), c("#f8d7da", "", "#f8d7da")),
          color = DT::styleInterval(CAT_INITIAL_ABS_RANGE + c(-1e-9, 1e-9), c("#7a0010", "", "#7a0010")),
          fontWeight = DT::styleInterval(CAT_INITIAL_ABS_RANGE + c(-1e-9, 1e-9), c("bold", "", "bold"))
        )
    })

    output$r2_warning <- renderUI({
      df <- regression_display()
      bad <- df[!df$R2_OK, , drop = FALSE]
      if (nrow(bad) == 0) {
        div(class = "success-text", "All the regressions of the samples meet the selected R\u00b2 threshold.")
      } else {
        div(
          class = "warning-text",
          p(paste0(
            nrow(bad), " measurement(s) have an R\u00b2 below the selected threshold (highlighted ",
            "in red in the table below, R2_OK = No). They have not been automatically excluded. ",
            "Look at their kinetics below: the automatic selection of the most linear part of ",
            "the window, or a shorter window, can help."
          )),
          p(paste0(
            bad$Measurement, " (R\u00b2 = ", ifelse(is.na(bad$R2), "NA", sprintf("%.4f", bad$R2)), ")",
            collapse = ", "
          ))
        )
      }
    })

    output$initial_abs_warning <- renderUI({
      df <- regression_display()
      r <- sprintf("%.1f", CAT_INITIAL_ABS_RANGE)
      bad <- df[cat_initial_abs_outside(df$Initial_Abs), , drop = FALSE]
      if (nrow(bad) == 0) {
        return(div(class = "success-text", paste0(
          "All the measurements have an Initial_Abs within the range ", r[1], "-", r[2], "."
        )))
      }
      div(
        class = "warning-text",
        p(paste0(
          nrow(bad), " measurement(s) have an Initial_Abs outside the range ", r[1], "-", r[2],
          " (highlighted in red in the table below). They have not been automatically excluded:"
        )),
        p(paste0(bad$Measurement, " (Initial_Abs = ", sprintf("%.4f", bad$Initial_Abs), ")", collapse = ", "))
      )
    })

    kinetic_view_server(
      input, output, session, "", "kinetic",
      choices = reactive({
        x <- imported_data()
        if (is.null(x)) character(0) else x$measurements
      }),
      table_id = "regression_table",
      rows = reactive(regression_display()$Measurement),
      draw = function(m) {
        reg <- if (is.null(regression_data())) NULL else regression_current()
        cat_plot_kinetic(imported_data()$data_long, reg, m)
      }
    )

    observeEvent(input$remove_regression, {
      req(regression_data())
      rows <- input$regression_table_rows_selected
      if (length(rows) == 0) {
        showNotification("Select at least one measurement to remove.", type = "warning")
        return()
      }
      current <- regression_data()
      drop <- regression_display()$Measurement[rows]
      remaining <- current[!current$Measurement %in% drop, , drop = FALSE]
      ids <- regression_display()$SampleID[!regression_display()$Measurement %in% drop]
      if (!any(ids == "Blank")) {
        showNotification("This removal is not possible: at least one Blank measurement must remain.", type = "error")
        return()
      }
      if (!any(ids != "Blank")) {
        showNotification("This removal is not possible: at least one sample measurement must remain.", type = "error")
        return()
      }
      regression_history(c(regression_history(), list(current)))
      regression_data(remaining)
      reset_activity()
      showNotification("Selected measurements removed. You can use 'Undo last removal' to restore them.", type = "message")
    })

    observeEvent(input$undo_regression, {
      h <- regression_history()
      if (length(h) == 0) {
        showNotification("There is no removal to undo.", type = "warning")
        return()
      }
      regression_data(h[[length(h)]])
      regression_history(h[-length(h)])
      reset_activity()
      showNotification("Last removal has been undone.", type = "message")
    })


    ## Tab 02 - blank correction --------------------------------------------

    output$mean_blank_slope <- renderPrint({
      req(regression_data())
      bd <- blank_data()
      if (is.null(bd)) {
        cat("The blank correction could not be calculated (no Blank measurement with a valid slope).")
        return(invisible(NULL))
      }
      cat("Mean Blank slope:", format_sig4(bd$Mean_Blank_Slope[1]), "a.u./min (subtracted from the slope of every sample)")
    })

    output$blank_table <- renderDT({
      bd <- blank_data()
      req(bd)
      datatable(
        format_table_sig4(bd[, c("Measurement", "SampleID", "Slope", "R2", "N", "Corrected_Slope")], integer_columns = "N"),
        options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE
      )
    })


    ## Tab 02 - activity, technical replicates, means -----------------------

    observeEvent(input$calculate_activity, {
      if (is.null(regression_data())) {
        showNotification("Run the linear regression first.", type = "warning")
        return()
      }
      bd <- blank_data()
      if (is.null(bd)) {
        showNotification(
          "The blank correction could not be calculated: at least one Blank measurement with a valid slope is required.",
          type = "error", duration = 10
        )
        return()
      }
      tryCatch(
        {
          act <- cat_calculate_activity(
            bd, measurements(),
            total_volume_uL = input$total_volume,
            epsilon = input$extinction_coefficient,
            optical_path = input$optical_path
          )
          replicate_data(act)
          replicate_history(list())
          activity_parameters(list(
            total_volume = input$total_volume,
            epsilon = input$extinction_coefficient,
            path = input$optical_path,
            mean_blank_slope = bd$Mean_Blank_Slope[1]
          ))
          reset_specific()
          showNotification("Catalase activities calculated successfully.", type = "message")
        },
        error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10)
      )
    })

    observeEvent(list(input$extinction_coefficient, input$optical_path), {
      if (!is.null(replicate_data())) {
        reset_activity()
        showNotification("Calculation parameters changed: catalase activities must be recalculated.", type = "warning")
      }
    }, ignoreInit = TRUE)

    output$activity_warning <- renderUI({
      r <- replicate_data()
      req(r)
      neg <- r$Measurement[!is.na(r[[CAT_ACTIVITY_COL]]) & r[[CAT_ACTIVITY_COL]] <= 0]
      if (length(neg) == 0) return(NULL)
      div(
        class = "warning-text",
        "Activity lower than or equal to zero (slope not steeper than the slope of the Blank): ",
        paste(neg, collapse = ", "), span(".", .noWS = "before")
      )
    })

    output$replicate_table <- renderDT({
      req(replicate_data())
      df <- flag_negative(replicate_data(), CAT_ACTIVITY_COL)
      r2_datatable(df) |> style_negative(df)
    })

    mean_results <- reactive({
      req(replicate_data())
      cat_create_mean_results(replicate_data())
    })

    output$volumes_warning <- renderUI({
      ids <- cat_several_volumes(mean_results())
      if (length(ids) == 0) return(NULL)
      div(
        class = "warning-text",
        paste0(
          length(ids), " sample(s) measured with different volumes of extract or dilution factors: ",
          paste(ids, collapse = ", "), ". These measurements are not technical replicates: ",
          "they are not averaged. Keep the measurement made with the appropriate volume by ",
          "removing the other one(s) in the technical replicate results above."
        )
      )
    })

    output$mean_table <- renderDT({
      datatable(format_table_sig4(mean_results(), integer_columns = "N_measurements"),
        options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE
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
      remaining <- current[-rows, , drop = FALSE]
      if (nrow(remaining) == 0) {
        showNotification("At least one technical replicate must remain.", type = "error")
        return()
      }
      replicate_history(c(replicate_history(), list(current)))
      replicate_data(remaining)
      reset_specific()
      showNotification(
        "Selected technical replicates removed and mean results recalculated. You can use 'Undo last removal' to restore them.",
        type = "message"
      )
    })

    observeEvent(input$undo_replicates, {
      h <- replicate_history()
      if (length(h) == 0) {
        showNotification("There is no technical replicate removal to undo.", type = "warning")
        return()
      }
      replicate_data(h[[length(h)]])
      replicate_history(h[-length(h)])
      reset_specific()
      showNotification("Last technical replicate removal has been undone.", type = "message")
    })


    ## Tab 03 - specific activity ---------------------------------------------

    protein_source <- protein_source_server(input, output, "", tab_means)

    observeEvent(input$calculate_specific_activity, {
      if (is.null(replicate_data())) {
        specific_status(list(type = "warning", text = "Calculate the catalase activity first (tab 02. Enzyme Activity)."))
        specific_data(NULL)
        return()
      }
      source <- protein_source()
      if (!isTRUE(source$ok)) {
        specific_status(list(type = "warning", text = source$message))
        specific_data(NULL)
        return()
      }
      attached <- cat_calculate_specific_activity(mean_results(), source)
      specific_data(attached$data)
      specific_status(protein_status_message(attached, source, "Specific activity"))
    })

    output$specific_activity_message <- renderUI({
      st <- specific_status()
      req(st)
      div(class = if (st$type == "success") "success-text" else "warning-text", st$text)
    })

    output$specific_activity_table <- renderDT({
      req(specific_data())
      datatable(format_table_sig4(specific_data()), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
    })


    ## Tab 04 - Excel export --------------------------------------------------

    output$download_results <- downloadHandler(
      filename = function() paste0("BEATOX_CAT_activity_", Sys.Date(), ".xlsx"),
      content = function(file) {
        sel <- input$export_sheets
        wb <- createWorkbook()
        skipped <- character(0)
        add_sheet <- function(name, df) {
          addWorksheet(wb, name)
          writeData(wb, name, df)
        }
        add_if <- function(key, name, df) {
          if (!key %in% sel) return()
          if (is.null(df)) skipped <<- c(skipped, name) else add_sheet(name, round_numeric(df))
        }
        add_if("measurements", "Measurement Table", if (is.null(measurements())) NULL else measurement_check())
        add_if("clean_long", "Clean Data - Long", imported_data()$data_long)
        add_if("clean_wide", "Clean Data - Wide", imported_data()$data_wide)
        add_if("regression", "Linear Regression", if (is.null(regression_data())) NULL else regression_current())
        add_if("blank", "Blank Correction", if (is.null(regression_data())) NULL else blank_data())
        add_if("replicate", "Technical Replicates", replicate_data())
        add_if("mean", "Mean Results", if (is.null(replicate_data())) NULL else cat_create_mean_results(replicate_data()))
        add_if("specific", "Specific Activity", specific_data())

        if ("parameters" %in% sel) {
          prm <- activity_parameters()
          rs <- regression_settings()
          val <- function(x) if (is.null(x)) "not calculated" else as.character(signif(x, 4))
          add_sheet("Analysis Parameters", flag_defaults(data.frame(
            Parameter = c(
              "Assay", "Method", "Regression window", "Automatic selection of the most linear part",
              "Minimum regression points", "R\u00b2 threshold (sample regressions)", "R\u00b2 acceptance rule",
              "Final volume in the cuvette", "Molar extinction coefficient of H2O2 (240 nm)",
              "Optical path", "Mean Blank slope", "1 U", "a.u."
            ),
            Value = c(
              "Catalase (CAT)",
              paste0("Claiborne, 1985 - https://doi.org/", REF_DOI[["claiborne"]]),
              if (is.null(rs)) "not calculated" else paste0(rs$window_start, " - ", rs$window_end),
              if (is.null(rs)) "not calculated" else if (rs$automatic) "Yes" else "No",
              if (is.null(rs)) "not calculated" else as.character(rs$min_points),
              as.character(input$r2_threshold),
              "R\u00b2 >= threshold (not applied to the Blank)",
              val(prm$total_volume), val(prm$epsilon), val(prm$path), val(prm$mean_blank_slope),
              "1 \u00b5mol of H2O2 decomposed per minute",
              AU_NOTE
            ),
            Unit = c("", "", "min", "", "points", "", "", "\u00b5L", "M\u207b\u00b9\u00b7cm\u207b\u00b9", "cm", "a.u./min", "", ""),
            stringsAsFactors = FALSE
          ), list("Regression window" = c(CAT_DEFAULTS$window_start, CAT_DEFAULTS$window_end), "Automatic selection of the most linear part" = "No", "Minimum regression points" = CAT_DEFAULTS$min_points, "R\u00b2 threshold (sample regressions)" = DEFAULT_R2_THRESHOLD, "Final volume in the cuvette" = CAT_DEFAULTS$total_volume, "Molar extinction coefficient of H2O2 (240 nm)" = CAT_DEFAULTS$epsilon, "Optical path" = CAT_DEFAULTS$path)))
        }

        if (length(skipped) > 0 || length(names(wb)) == 0) {
          add_sheet("Notes", data.frame(
            Note = if (length(skipped) > 0) {
              paste0("Sheet not exported because the corresponding analysis step has not been completed: ", skipped)
            } else {
              "No sheet selected."
            },
            stringsAsFactors = FALSE
          ))
        }
        for (s in names(wb)) setColWidths(wb, sheet = s, cols = 1:20, widths = "auto")
        saveWorkbook(wb, file, overwrite = TRUE)
      }
    )


    ## Example mode: combined file already imported ----------------------------

    if (!is.null(ex)) isolate({
      result <- cat_import_combined(beatox_example_file(ex$file))
      imported_data(result)
      import_snapshot(list(type = "combined", files = ex$file, sheet = NULL))
      measurements(cat_default_measurement_table(result$measurements, CAT_DEFAULTS$sample_volume))
    })


    ## Settings of the current results, for the R code module ------------------

    log_register(log, "catalase", function() {
      reps <- replicate_data()
      snap <- import_snapshot()
      prm <- activity_parameters()
      rs <- regression_settings()
      if (is.null(reps) || is.null(snap) || is.null(prm) || is.null(rs)) return(NULL)
      c(snap, list(
        measurement_table = measurements(),
        window_start = rs$window_start,
        window_end = rs$window_end,
        automatic = rs$automatic,
        min_points = rs$min_points,
        r2_threshold = input$r2_threshold,
        removed_measurements = removed_measurements_from(regression_history(), regression_data()),
        epsilon = prm$epsilon,
        total_volume = prm$total_volume,
        optical_path = prm$path,
        removed_replicates = removed_measurements_from(replicate_history(), reps),
        proteins = protein_source_state(input, "", !is.null(specific_data()))
      ))
    })

    invisible(list(means = mean_results, specific = specific_data))
  })
}

# Measurements removed by the user, from an undo history.
removed_measurements_from <- function(history, current) {
  if (length(history) == 0 || is.null(current)) return(character(0))
  setdiff(history[[1]]$Measurement, current$Measurement)
}
