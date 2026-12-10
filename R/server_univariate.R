#' Server logic of the Univariate tests module.
#' @noRd
uni_server <- function(input, output, session, example = FALSE, log = NULL) {

  # Univariate tests module - reactive storage ================================

  uni_imported <- reactiveVal(NULL)
  # Values removed from the analysis of one variable (the other variables
  # of the individual are kept), with the reason of the removal
  uni_excluded <- reactiveVal(data.frame(Row_ID = integer(0), Variable = character(0),
                                         Reason = character(0), stringsAsFactors = FALSE))
  uni_excluded_history <- reactiveVal(list())
  # Titles of the graph, stored for each variable (one named
  # character vector per input; names = variables).
  UNI_TEXT_INPUTS <- c("uni_title", "uni_subtitle", "uni_x_label", "uni_y_label")
  uni_texts <- reactiveVal(list())

  output$uni_has_data <- reactive(!is.null(uni_imported()))
  outputOptions(output, "uni_has_data", suspendWhenHidden = FALSE)


  ## Tab 01 - Data import ----------------------------------------------------

  uni_set_data <- function(result, notify = TRUE) {
    uni_imported(result)
    uni_excluded(uni_excluded()[0, ])
    uni_excluded_history(list())
    if (is.null(result)) {
      uni_texts(list())
      updateSelectInput(session, "uni_variable", choices = character(0))
      updateSelectInput(session, "uni_reference", choices = character(0))
      return(invisible(NULL))
    }
    vars <- result$variables
    uni_texts(setNames(lapply(UNI_TEXT_INPUTS, function(i) setNames(rep("", length(vars)), vars)), UNI_TEXT_INPUTS))
    for (i in UNI_TEXT_INPUTS) updateTextInput(session, i, value = "")
    updateSelectInput(session, "uni_variable", choices = setNames(vars, stats_biomarker_label(vars)), selected = vars[1])
    conditions <- levels(result$data$Condition)
    updateSelectInput(session, "uni_reference", choices = conditions, selected = conditions[1])
    if (notify) showNotification("Data table imported.", type = "message")
  }

  observeEvent(input$uni_data_file, {
    file <- input$uni_data_file
    req(file)
    result <- tryCatch(
      {
        out <- stats_prepare_data(stats_read_table(file$datapath, file$name))
        out$file_name <- file$name
        out
      },
      error = function(e) {
        showNotification(paste0("Import failed: ", conditionMessage(e)), type = "error", duration = 12)
        NULL
      }
    )
    uni_set_data(result)
  })

  # Example mode: example data table already loaded
  if (isTRUE(example)) isolate({
    f <- beatox_example_file(EXAMPLE_SETTINGS$stats_file)
    out <- stats_prepare_data(stats_read_table(f, basename(f)))
    out$file_name <- basename(f)
    uni_set_data(out, notify = FALSE)
  })

  output$uni_import_status <- renderUI({
    imp <- uni_imported()
    if (is.null(imp)) return(p(class = "warning-text", "No data table imported yet."))
    d <- imp$data
    n_per_condition <- table(d$Condition)
    div(
      class = "status-box",
      p(class = "success-text", "File '", imp$file_name, "' imported: ", nrow(d), " individuals."),
      tags$ul(
        tags$li(strong("Groups: "), paste0(names(n_per_condition), " (", as.integer(n_per_condition), ")", collapse = ", ")),
        tags$li(strong("Variables: "), paste(stats_biomarker_label(imp$variables), collapse = ", ")),
        if (imp$has_tank) tags$li(em("Tank column present: not used by the univariate tests (individuals = experimental units)."))
      ),
      if (length(imp$warnings) > 0) div(p(class = "warning-text", "Warnings:"), tags$ul(lapply(imp$warnings, tags$li)))
    )
  })

  output$uni_replaced_table <- renderDT({
    imp <- uni_imported()
    req(imp)
    rep <- imp$replaced
    if (is.null(rep) || nrow(rep) == 0) {
      return(datatable(data.frame(Note = "No invalid values."), options = list(dom = "t"), rownames = FALSE))
    }
    datatable(format_table_sig4(group_column_names(rep)), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  output$uni_data_table <- renderDT({
    imp <- uni_imported()
    req(imp)
    df <- imp$data |> select(-Row_ID)
    df$Condition <- as.character(df$Condition)
    df <- group_column_names(df)
    if (!imp$has_tank) df$Tank <- NULL
    datatable(format_table_sig4(df), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })


  ## Settings ------------------------------------------------------------------

  uni_alpha <- reactive({
    a <- suppressWarnings(as.numeric(input$uni_alpha))
    if (length(a) == 0 || is.na(a) || a <= 0 || a >= 1) UNI_DEFAULT_ALPHA else a
  })

  uni_settings <- reactive({
    list(
      alpha = uni_alpha(),
      comparisons = if (is.null(input$uni_comparisons)) "all" else input$uni_comparisons,
      reference = input$uni_reference,
      p_adjust = if (is.null(input$uni_p_adjust)) "holm" else input$uni_p_adjust,
      test = if (is.null(input$uni_test)) "auto" else input$uni_test,
      protected = !identical(input$uni_protected, FALSE),
      letter_order = if (identical(input$uni_letter_order, "groups")) "groups" else "mean"
    )
  })

  # data without the removed values
  uni_clean_data <- reactive({
    imp <- uni_imported()
    req(imp)
    stats_apply_exclusions(imp$data, uni_excluded())
  })

  uni_run <- function(variable) {
    # evaluated here, outside uni_analyse_safely(): a req() inside its
    # tryCatch() would leave the promise interrupted (R warning on reuse)
    force(variable)
    s <- uni_settings()
    res <- uni_analyse_safely(
      data = uni_clean_data(), variable = variable, alpha = s$alpha,
      comparisons = s$comparisons, reference = s$reference, p_adjust = s$p_adjust,
      test = s$test, protected = s$protected, letter_order = s$letter_order
    )
    res$unit <- example_unit(uni_imported()$file_name, variable)
    res
  }

  uni_current_variable <- reactive({
    imp <- uni_imported()
    req(imp, input$uni_variable, input$uni_variable %in% imp$variables)
    input$uni_variable
  })

  uni_result <- reactive(uni_run(uni_current_variable()))

  uni_ok_result <- reactive({
    res <- uni_result()
    validate(need(is.null(res$error), res$error))
    res
  })

  uni_all_results <- reactive({
    imp <- uni_imported()
    req(imp)
    setNames(lapply(imp$variables, uni_run), imp$variables)
  })


  ## Graph appearance and titles -----------------------------------------------

  uni_style <- graph_style_server(
    input, output, session, "uni_",
    conditions = reactive({
      imp <- uni_imported()
      if (is.null(imp)) character(0) else levels(imp$data$Condition)
    })
  )

  observeEvent(input$uni_variable, {
    v <- input$uni_variable
    tx <- isolate(uni_texts())
    for (i in names(tx)) {
      if (!is.null(v) && v %in% names(tx[[i]])) updateTextInput(session, i, value = tx[[i]][[v]])
    }
  })

  lapply(UNI_TEXT_INPUTS, function(i) {
    observeEvent(input[[i]], {
      v <- input$uni_variable
      tx <- uni_texts()
      if (!is.null(v) && i %in% names(tx) && v %in% names(tx[[i]]) && tx[[i]][[v]] != input[[i]]) {
        tx[[i]][[v]] <- input[[i]]
        uni_texts(tx)
      }
    }, ignoreInit = TRUE)
  })

  uni_text_of <- function(i, v) {
    tx <- uni_texts()
    if (!is.null(v) && i %in% names(tx) && v %in% names(tx[[i]])) tx[[i]][[v]] else ""
  }

  uni_draw <- function(res, show_test = NULL, show_x_title = TRUE) {
    v <- res$variable
    if (is.null(show_test)) show_test <- !identical(input$uni_show_test, FALSE)
    uni_plot(
      res,
      type = if (is.null(input$uni_plot_type)) "mean_ci" else input$uni_plot_type,
      show_points = !identical(input$uni_show_points, FALSE),
      show_test = show_test && !identical(input$uni_show_test, FALSE),
      show_x_title = show_x_title,
      title = uni_text_of("uni_title", v),
      subtitle = uni_text_of("uni_subtitle", v),
      x_label = uni_text_of("uni_x_label", v),
      y_label = uni_text_of("uni_y_label", v),
      style = uni_style$style()
    )
  }


  ## Tab 02 - Statistical tests ------------------------------------------------

  # Table that can be sorted by clicking on the headers (numbers kept
  # numeric, rounded to 4 significant digits)
  uni_sortable_dt <- function(df, page_length = 50) {
    if (is.null(df) || nrow(df) == 0) return(datatable(data.frame()))
    df <- group_column_names(df)
    for (col in names(df)) if (is.numeric(df[[col]])) df[[col]] <- signif(df[[col]], 4)
    datatable(
      df,
      options = list(dom = if (nrow(df) > page_length) "tip" else "t", scrollX = TRUE, ordering = TRUE,
                     pageLength = page_length, order = list()),
      rownames = FALSE
    )
  }

  uni_dt <- function(df, page_length = 50) {
    if (is.null(df) || nrow(df) == 0) return(datatable(data.frame()))
    for (col in names(df)) {
      if (is.numeric(df[[col]]) && grepl("p value", col, fixed = TRUE)) df[[col]] <- stats_format_p(df[[col]])
    }
    datatable(
      stats_format_table(df, integer_columns = c("N")),
      options = list(dom = if (nrow(df) > page_length) "tip" else "t", scrollX = TRUE, ordering = FALSE,
                     pageLength = page_length),
      rownames = FALSE
    )
  }

  output$uni_decision <- renderUI({
    res <- uni_result()
    if (!is.null(res$error)) return(div(class = "formula-box", p(class = "warning-text", "Analysis not possible: ", res$error)))
    sig <- res$global$`p value` < res$alpha
    n_i <- table(res$data$Condition)
    pw <- res$pairwise
    sig_pw <- pw[pw$`Significant difference` == "Yes", , drop = FALSE]
    pairs_txt <- if (nrow(sig_pw) == 0) {
      "none"
    } else {
      paste0(sig_pw$Group_2, " vs ", sig_pw$Group_1, " (", sig_pw$Significance, ")", collapse = "; ")
    }
    div(
      class = "formula-box",
      p(
        strong(res$label), span(": ", .noWS = "before"), res$n, " biological replicates in ", res$k, span(" groups (", .noWS = "after"),
        paste0(names(n_i), ": ", as.integer(n_i), collapse = "; "), span(").", .noWS = "before")
      ),
      div(class = "formula", res$test_line),
      p(
        class = if (sig) "success-text" else "",
        if (sig) paste0("p < ", res$alpha, ": significant difference between the groups.")
        else paste0("p \u2265 ", res$alpha, ": no significant difference between the groups.")
      ),
      tags$ul(
        tags$li(strong("Normality (Shapiro-Wilk): "), res$decision$normality, span(".", .noWS = "before")),
        tags$li(strong("Homogeneity of variances (Levene): "), res$decision$homogeneity, span(".", .noWS = "before")),
        tags$li(strong("Test used: "), res$decision$choice),
        tags$li(
          strong("Effect size: "), res$global$`Effect size`, " = ",
          stats_fmt(res$global$`Effect size value`), span(".", .noWS = "before")
        ),
        if (res$k > 2) tags$li(strong("Pairwise comparisons: "), res$posthoc, span(".", .noWS = "before")),
        tags$li(strong("Significant comparisons: "), pairs_txt, span(".", .noWS = "before"))
      ),
      if (res$k > 2 && sig && nrow(sig_pw) == 0) {
        p(class = "warning-text",
          "Note: the global test is significant but no pairwise comparison is: the groups differ ",
          "overall, but no single comparison is strong enough after correction for multiple comparisons.")
      } else if (res$k > 2 && !sig && nrow(sig_pw) > 0) {
        p(class = "warning-text",
          "Note: the global test is not significant but ", nrow(sig_pw), " pairwise comparison(s) are. ",
          if (isTRUE(res$protected)) "They are not shown on the graph (option of the menu 'Edit the graph')."
          else "Interpret with caution.")
      }
    )
  })

  output$uni_plot <- renderPlot({
    res <- uni_ok_result()
    hover_capture(session, "uni_plot", uni_draw(res))
  })

  hover_tooltip_server(input, output, session, "uni_plot")

  figure_download_server(
    input, output, "uni_plot_dl",
    draw = function() uni_draw(uni_ok_result()),
    file_stem = function() paste0("BEATOX_univariate_", input$uni_variable)
  )



  output$uni_descriptive_table <- renderDT(uni_dt(uni_ok_result()$descriptive))
  output$uni_shapiro_table <- renderDT(uni_dt(uni_ok_result()$shapiro))
  output$uni_shapiro_resid_table <- renderDT(uni_dt(uni_ok_result()$shapiro_resid))
  output$uni_outliers_note <- renderUI({
    o <- uni_ok_result()$outliers
    if (nrow(o) == 0) return(p(class = "success-text", "No potential outliers (Tukey's rule)."))
    p(class = "warning-text", style = "font-weight: 400;",
      nrow(o), " potential outlier(s): ", paste0(o$Sample, " (", o$Group, ")", collapse = ", "), span(". ", .noWS = "before"),
      "They are not removed automatically: remove a value only for a documented technical or ",
      "biological reason (see tab 00. Statistical strategy).")
  })

  # Values of the current variable (removed values excluded), with the
  # potential outliers (Tukey's rule within each group)
  uni_values_current <- reactive({
    v <- uni_current_variable()
    d <- uni_clean_data()
    df <- data.frame(Row_ID = d$Row_ID, Sample = d$Sample, Condition = as.character(d$Condition),
                     Value = d[[v]], stringsAsFactors = FALSE)
    df <- df[!is.na(df$Value), , drop = FALSE]
    flag <- rep("", nrow(df))
    for (g in unique(df$Condition)) {
      i <- which(df$Condition == g)
      q <- stats::quantile(df$Value[i], c(0.25, 0.75), names = FALSE)
      iqr <- q[2] - q[1]
      flag[i][df$Value[i] < q[1] - 1.5 * iqr | df$Value[i] > q[2] + 1.5 * iqr] <- "Yes"
    }
    df$`Potential outlier` <- flag
    df
  })

  output$uni_values_table <- renderDT({
    df <- uni_values_current()
    datatable(
      format_table_sig4(group_column_names(df |> select(-Row_ID))),
      selection = list(mode = "multiple"),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  uni_push_history <- function() {
    h <- uni_excluded_history()
    h[[length(h) + 1L]] <- uni_excluded()
    uni_excluded_history(h)
  }

  observeEvent(input$uni_remove_values, {
    df <- uni_values_current()
    selected <- input$uni_values_table_rows_selected
    if (length(selected) == 0) {
      showNotification("Select at least one value to remove.", type = "warning")
      return()
    }
    reason <- trimws(input$uni_removal_reason)
    if (!nzchar(reason)) {
      showNotification(
        "Please give the biological or technical reason for the removal (it is recorded in the export).",
        type = "warning", duration = 8
      )
      return()
    }
    remaining <- df[-selected, , drop = FALSE]
    groups <- unique(df$Condition)
    left <- vapply(groups, function(g) sum(remaining$Condition == g), integer(1))
    if (any(left < 2)) {
      showNotification(
        paste0("This removal is not possible: each group must keep at least 2 values (",
               paste(groups[left < 2], collapse = ", "), ")."),
        type = "error", duration = 8
      )
      return()
    }
    uni_push_history()
    uni_excluded(rbind(
      uni_excluded(),
      data.frame(Row_ID = df$Row_ID[selected], Variable = input$uni_variable, Reason = reason,
                 stringsAsFactors = FALSE)
    ))
    updateTextInput(session, "uni_removal_reason", value = "")
    showNotification(
      paste0(length(selected), " value(s) removed from the analysis of ",
             stats_biomarker_label(input$uni_variable),
             " (the other variables of these individuals are kept). Use 'Undo last removal' to restore them."),
      type = "message"
    )
  })

  observeEvent(input$uni_undo_values, {
    h <- uni_excluded_history()
    if (length(h) == 0) {
      showNotification("There is no removal to undo.", type = "warning")
      return()
    }
    uni_excluded(h[[length(h)]])
    uni_excluded_history(h[-length(h)])
    showNotification("Last removal has been undone.", type = "message")
  })

  observeEvent(input$uni_restore_values, {
    req(input$uni_variable)
    cur <- uni_excluded()
    if (!any(cur$Variable == input$uni_variable)) {
      showNotification("No removed values for this variable.", type = "warning")
      return()
    }
    uni_push_history()
    uni_excluded(cur[cur$Variable != input$uni_variable, , drop = FALSE])
    showNotification(paste0("All values of ", stats_biomarker_label(input$uni_variable), " restored."),
                     type = "message")
  })

  uni_excluded_detail <- reactive({
    imp <- uni_imported()
    req(imp)
    ex <- uni_excluded()
    if (nrow(ex) == 0) {
      return(data.frame(Variable = character(0), Sample = character(0), Condition = character(0),
                        Value = numeric(0), Reason = character(0), check.names = FALSE))
    }
    d <- imp$data
    idx <- match(ex$Row_ID, d$Row_ID)
    data.frame(
      Variable = stats_biomarker_label(ex$Variable),
      Sample = d$Sample[idx],
      Condition = as.character(d$Condition[idx]),
      Value = unname(mapply(function(v, i) d[[v]][i], ex$Variable, idx)),
      Reason = ex$Reason,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })

  output$uni_excluded_table <- renderDT({
    datatable(format_table_sig4(group_column_names(uni_excluded_detail())),
              options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  output$uni_levene_table <- renderDT(uni_dt(uni_ok_result()$levene))
  output$uni_global_table <- renderDT(uni_dt(uni_ok_result()$global))
  output$uni_posthoc_method <- renderUI(p(em(uni_ok_result()$posthoc)))
  output$uni_pairwise_table <- renderDT(uni_sortable_dt(uni_ok_result()$pairwise))


  ## Tab 03 - Summary --------------------------------------------------------

  uni_summary <- reactive({
    all <- uni_all_results()
    do.call(rbind, lapply(names(all), function(v) uni_summary_row(all[[v]], v)))
  })

  output$uni_summary_table <- renderDT(uni_dt(uni_summary()))


  ## Tab 04 - Figure composer -------------------------------------------------

  figure_composer_server(
    input, output, session, "uni_",
    responses = reactive({
      all <- uni_all_results()
      ok <- names(all)[vapply(all, function(r) is.null(r$error), logical(1))]
      stats::setNames(ok, stats_biomarker_label(ok))
    }),
    spec_of = function(v) uni_graph_spec(uni_all_results()[[v]]),
    conditions = reactive({
      imp <- uni_imported()
      if (is.null(imp)) character(0) else levels(imp$data$Condition)
    }),
    file_stem = "BEATOX_univariate_figure"
  )


  ## Tab 05 - Export ----------------------------------------------------------

  # One table gathering a part of the results of every variable
  uni_gather <- function(part) {
    all <- uni_all_results()
    rows <- lapply(names(all), function(v) {
      res <- all[[v]]
      if (!is.null(res$error)) return(NULL)
      df <- res[[part]]
      if (is.null(df) || nrow(df) == 0) return(NULL)
      cbind(`Variable` = res$label, df, stringsAsFactors = FALSE)
    })
    rows <- rows[!vapply(rows, is.null, logical(1))]
    if (length(rows) == 0) return(NULL)
    bind_rows(rows)
  }

  uni_letters_table <- function() {
    all <- uni_all_results()
    rows <- lapply(names(all), function(v) {
      res <- all[[v]]
      if (!is.null(res$error)) return(NULL)
      ann <- res$annotation
      lab <- if (ann$type == "bracket") {
        stats::setNames(c("", ann$label), ann$pair)
      } else {
        ann$labels
      }
      data.frame(
        `Variable` = res$label,
        Group = names(lab),
        Annotation = unname(lab),
        Type = switch(ann$type, letters = "Letters", stars = paste0("Stars vs ", ann$reference), bracket = "Stars (2 groups)"),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    bind_rows(rows[!vapply(rows, is.null, logical(1))])
  }

  output$uni_download_results <- downloadHandler(
    filename = function() paste0("BEATOX_univariate_tests_", Sys.Date(), ".xlsx"),
    content = function(file) {
      req(uni_imported())
      sel <- input$uni_export_sheets
      wb <- openxlsx::createWorkbook()
      add_sheet <- function(name, df) {
        if (is.null(df) || nrow(df) == 0) return(invisible(NULL))
        openxlsx::addWorksheet(wb, name)
        df <- group_column_names(df)
        openxlsx::writeData(wb, name, df)
        openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = "auto")
      }
      round_df <- function(df) if (is.null(df)) NULL else round_numeric(df)
      if ("data" %in% sel) {
        d <- uni_imported()$data |> select(-Row_ID)
        d$Condition <- as.character(d$Condition)
        if (!uni_imported()$has_tank) d$Tank <- NULL
        add_sheet("Imported Data", d)
      }
      if ("summary" %in% sel) add_sheet("Summary", round_df(uni_summary()))
      if ("descriptive" %in% sel) add_sheet("Descriptive Statistics", round_df(uni_gather("descriptive")))
      if ("shapiro" %in% sel) {
        add_sheet("Normality of Residuals", round_df(uni_gather("shapiro_resid")))
        add_sheet("Normality per Group", round_df(uni_gather("shapiro")))
      }
      if ("outliers" %in% sel) add_sheet("Potential Outliers", round_df(uni_gather("outliers")))
      if ("excluded" %in% sel) add_sheet("Removed Values", round_df(uni_excluded_detail()))
      if ("levene" %in% sel) add_sheet("Homogeneity of Variances", round_df(uni_gather("levene")))
      if ("global" %in% sel) add_sheet("Global Tests", round_df(uni_gather("global")))
      if ("pairwise" %in% sel) add_sheet("Pairwise Comparisons", round_df(uni_gather("pairwise")))
      if ("letters" %in% sel) add_sheet("Letters and Stars", uni_letters_table())
      if ("parameters" %in% sel) {
        s <- uni_settings()
        add_sheet("Analysis Parameters", data.frame(
          Parameter = c(
            "Data file", "Significance threshold (alpha)", "Pairwise comparisons", "Reference group",
            "Tests", "Correction of the p-values", "Pairwise differences shown only if the global test is significant",
            "Order of the letters", "Normality test", "Homogeneity of variances test", "Software"
          ),
          Value = c(
            uni_imported()$file_name, as.character(s$alpha),
            if (s$comparisons == "reference") "Each group vs reference" else "All pairs",
            if (s$comparisons == "reference") s$reference else "-",
            names(UNI_TEST_CHOICES)[UNI_TEST_CHOICES == s$test],
            paste0(names(UNI_P_ADJUST)[UNI_P_ADJUST == s$p_adjust], " (Dunn tests; Tukey, Dunnett and Games-Howell: own correction)"),
            if (s$protected) "Yes" else "No",
            names(LETTER_ORDER_CHOICES)[LETTER_ORDER_CHOICES == s$letter_order],
            "Shapiro-Wilk on the residuals of the one-way model (threshold 0.05)",
            "Levene, centered on the medians (Brown-Forsythe)",
            APP_VERSION
          ),
          stringsAsFactors = FALSE
        ))
      }
      if (length(names(wb)) == 0) {
        openxlsx::addWorksheet(wb, "Notes")
        openxlsx::writeData(wb, "Notes", data.frame(Note = "No sheet selected, or no result."))
      }
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  uni_graph_list <- function() {
    all <- uni_all_results()
    ok <- names(all)[vapply(all, function(r) is.null(r$error), logical(1))]
    lapply(ok, function(v) {
      res <- all[[v]]
      list(name = gsub("[^A-Za-z0-9]+", "_", v), draw = function() uni_draw(res), width = 10, height = 8)
    })
  }

  output$uni_download_graphs_pdf <- downloadHandler(
    filename = function() paste0("BEATOX_univariate_graphs_", Sys.Date(), ".pdf"),
    content = function(file) {
      graphs <- uni_graph_list()
      req(length(graphs) > 0)
      grDevices::pdf(file, width = 10, height = 8)
      tryCatch(for (g in graphs) g$draw(), finally = grDevices::dev.off())
    }
  )

  output$uni_download_graphs_png <- downloadHandler(
    filename = function() paste0("BEATOX_univariate_graphs_PNG_300dpi_", Sys.Date(), ".zip"),
    content = function(file) {
      graphs <- uni_graph_list()
      req(length(graphs) > 0)
      folder <- file.path(tempfile("beatox_uni_"), paste0("BEATOX_univariate_graphs_", Sys.Date()))
      dir.create(folder, recursive = TRUE)
      for (g in graphs) {
        path <- file.path(folder, paste0(g$name, ".png"))
        grDevices::png(path, width = 3000, height = 2400, res = 300)
        tryCatch(g$draw(), finally = grDevices::dev.off())
      }
      zip::zipr(file, folder)
    },
    contentType = "application/zip"
  )


  ## Settings of the current results, for the R code module -------------------

  log_register(log, "univariate", function() {
    imp <- uni_imported()
    if (is.null(imp)) return(NULL)
    s <- uni_settings()
    list(
      file = imp$file_name,
      alpha = s$alpha,
      comparisons = s$comparisons,
      reference = if (s$comparisons == "reference") s$reference else NULL,
      p_adjust = s$p_adjust,
      test = s$test,
      protected = s$protected,
      letter_order = s$letter_order,
      exclusions = {
        ex <- uni_excluded()
        if (nrow(ex) == 0) NULL else data.frame(
          Row_ID = ex$Row_ID,
          Sample = imp$data$Sample[match(ex$Row_ID, imp$data$Row_ID)],
          Variable = ex$Variable, Reason = ex$Reason, stringsAsFactors = FALSE
        )
      }
    )
  })

  # Results shared with the other modules (IBR-T, figure composer)
  uni_all_results
}
