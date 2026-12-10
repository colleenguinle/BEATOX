#' Server logic of the Statistical models module.
#' @noRd
stats_server <- function(input, output, session, example = FALSE, log = NULL) {

  # Statistical Analyses module - reactive storage ===========================

  stats_imported <- reactiveVal(NULL)
  stats_excluded <- reactiveVal(data.frame(Row_ID = integer(0), Variable = character(0),
                                           Reason = character(0), stringsAsFactors = FALSE))
  stats_excluded_history <- reactiveVal(list())
  # Distribution and justification of each variable
  stats_families <- reactiveVal(character(0))
  stats_justifications <- reactiveVal(character(0))
  # Titles of the graph of tab 03, stored for each variable:
  # one named character vector (names = variables) per input.
  STATS_TEXT_INPUTS <- c("stats_title", "stats_subtitle", "stats_x_label", "stats_y_label")
  stats_texts <- reactiveVal(list())

  output$stats_has_data <- reactive(!is.null(stats_imported()))
  output$stats_has_tank <- reactive(isTRUE(stats_imported()$has_tank))
  outputOptions(output, "stats_has_data", suspendWhenHidden = FALSE)
  outputOptions(output, "stats_has_tank", suspendWhenHidden = FALSE)


  ## Tab 01 - Data import ----------------------------------------------------

  output$stats_example_format <- renderTable(
    {
      data.frame(
        Sample = c("T1 I1", "T1 I2", "T2 I1", "T5 I1"),
        Condition = c("Control", "Control", "Control", "Exposed"),
        Tank = c("T1", "T1", "T2", "T5"),
        Proteins = c("2.91", "2.37", "2.91", "3.02"),
        GST = c("11.28", "10.09", "7.52", ""),
        AChE = c("25.38", "21.85", "19.88", "18.37"),
        check.names = FALSE
      )
    },
    striped = TRUE,
    bordered = TRUE
  )

  observeEvent(input$stats_data_file, {
    file <- input$stats_data_file
    req(file)

    result <- tryCatch(
      {
        raw <- stats_read_table(file$datapath, file$name)
        out <- stats_prepare_data(raw)
        out$file_name <- file$name
        out
      },
      error = function(e) {
        showNotification(paste0("Import failed: ", conditionMessage(e)), type = "error", duration = 12)
        NULL
      }
    )

    stats_set_data(result)
  })

  # Stores an imported data table and resets the settings that depend on it
  stats_set_data <- function(result, notify = TRUE) {
    stats_imported(result)
    stats_excluded(stats_excluded()[0, ])
    stats_excluded_history(list())

    if (!is.null(result)) {
      vars <- result$variables
      stats_families(setNames(rep(STATS_DEFAULT_FAMILY, length(vars)), vars))
      stats_justifications(setNames(rep("", length(vars)), vars))
      stats_texts(setNames(lapply(STATS_TEXT_INPUTS, function(i) setNames(rep("", length(vars)), vars)),
                           STATS_TEXT_INPUTS))
      for (i in STATS_TEXT_INPUTS) updateTextInput(session, i, value = "")
      updateSelectInput(session, "stats_variable",
                        choices = setNames(vars, stats_biomarker_label(vars)), selected = vars[1])
      conditions <- levels(result$data$Condition)
      updateSelectInput(session, "stats_reference", choices = conditions, selected = conditions[1])
      updateCheckboxInput(session, "stats_ignore_tank", value = FALSE)
      if (notify) showNotification(
        paste0(
          "Data table imported. ",
          if (result$has_tank) "Tank column detected: the tank effect is included in the models."
          else "No Tank column: each individual (biological replicate) is an experimental unit."
        ),
        type = "message", duration = 8
      )
    } else {
      stats_families(character(0))
      stats_justifications(character(0))
      stats_texts(list())
      updateSelectInput(session, "stats_variable", choices = character(0))
      updateSelectInput(session, "stats_reference", choices = character(0))
    }
  }

  # Example mode: example data table already loaded
  if (isTRUE(example)) isolate({
    f <- beatox_example_file(EXAMPLE_SETTINGS$stats_file)
    out <- stats_prepare_data(stats_read_table(f, basename(f)))
    out$file_name <- basename(f)
    stats_set_data(out, notify = FALSE)
  })

  output$stats_import_status <- renderUI({
    imp <- stats_imported()
    if (is.null(imp)) return(p(class = "warning-text", "No data table imported yet."))
    d <- imp$data
    n_per_condition <- table(d$Condition)
    tanks_per_condition <- tapply(d$Tank, d$Condition, function(x) length(unique(x)))
    div(
      class = "status-box",
      p(class = "success-text",
        "File '", imp$file_name, "' imported: ", nrow(d), " individuals",
        if (imp$has_tank) paste0(" in ", length(unique(d$Tank)), " tanks") else "", span(".", .noWS = "before")),
      tags$ul(
        tags$li(
          strong("Design: "),
          if (imp$has_tank) {
            "Tank column detected: Group (fixed effect) + Tank (random effect); tanks are the experimental units."
          } else {
            "no Tank column: Group (fixed effect); individuals (biological replicates) are the experimental units."
          }
        ),
        tags$li(
          strong("Groups: "), nlevels(d$Condition), " - ",
          paste0(
            names(n_per_condition), " (",
            if (imp$has_tank) paste0(tanks_per_condition[names(n_per_condition)], " tanks, ") else "",
            as.integer(n_per_condition), " individuals)",
            collapse = ", "
          )
        ),
        tags$li(strong("Variables: "), paste(stats_biomarker_label(imp$variables), collapse = ", "))
      ),
      if (length(imp$warnings) > 0) {
        div(p(class = "warning-text", "Warnings:"), tags$ul(lapply(imp$warnings, tags$li)))
      }
    )
  })

  stats_simple_dt <- function(df, integer_columns = character(0), page_length = 100) {
    df <- group_column_names(df)
    datatable(
      stats_format_table(df, integer_columns = integer_columns),
      options = list(
        dom = if (nrow(df) > page_length) "tip" else "t",
        scrollX = TRUE, ordering = FALSE, pageLength = page_length
      ),
      rownames = FALSE
    )
  }

  output$stats_design_table <- renderDT({
    imp <- stats_imported()
    req(imp)
    stats_simple_dt(
      stats_design_summary(stats_clean_data(), imp$variables, imp$has_tank),
      integer_columns = c("N tanks", "N biological replicates")
    )
  })

  output$stats_replaced_table <- renderDT({
    imp <- stats_imported()
    req(imp)
    stats_simple_dt(imp$replaced, page_length = 25)
  })

  output$stats_data_table <- renderDT({
    imp <- stats_imported()
    req(imp)
    df <- imp$data |> select(-Row_ID)
    df$Condition <- as.character(df$Condition)
    if (!imp$has_tank) df$Tank <- NULL
    datatable(format_table_sig4(group_column_names(df)), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })


  ## Common settings and helpers ---------------------------------------------

  stats_clean_data <- reactive({
    imp <- stats_imported()
    req(imp)
    stats_apply_exclusions(imp$data, stats_excluded())
  })

  stats_alpha_value <- reactive({
    a <- suppressWarnings(as.numeric(gsub(",", ".", trimws(input$stats_alpha), fixed = TRUE)))
    if (length(a) == 0 || is.na(a) || a <= 0 || a >= 1) STATS_DEFAULT_ALPHA else a
  })

  stats_current_variable <- reactive({
    imp <- stats_imported()
    req(imp, input$stats_variable)
    req(input$stats_variable %in% imp$variables)
    input$stats_variable
  })

  stats_family_of <- function(v) {
    f <- stats_families()
    if (v %in% names(f)) f[[v]] else STATS_DEFAULT_FAMILY
  }

  stats_use_tank <- reactive({
    imp <- stats_imported()
    isTRUE(imp$has_tank) && !isTRUE(input$stats_ignore_tank)
  })

  stats_run <- function(data, variable, robustness = isTRUE(input$stats_robustness)) {
    # evaluated here, outside stats_analyse_safely() (see uni_run)
    force(data)
    force(variable)
    res <- stats_analyse_safely(
      data = data,
      variable = variable,
      family = stats_family_of(variable),
      alpha = stats_alpha_value(),
      comparisons = if (is.null(input$stats_comparisons)) "reference" else input$stats_comparisons,
      reference = input$stats_reference,
      robustness = robustness,
      ignore_tank = isTRUE(input$stats_ignore_tank),
      variance_model = if (is.null(input$stats_variance_model)) "common" else input$stats_variance_model,
      has_tank = isTRUE(stats_imported()$has_tank)
    )
    res$unit <- example_unit(stats_imported()$file_name, variable)
    res
  }


  ## Colors of the conditions (all graphs of the module) --------------------

  stats_all_conditions <- reactive({
    imp <- stats_imported()
    if (is.null(imp)) character(0) else levels(imp$data$Condition)
  })

  # Graph editor (tab 03): appearance of the graphs and colors of the
  # groups (all graphs of the module)
  stats_style <- graph_style_server(input, output, session, "stats_", conditions = stats_all_conditions)
  stats_colours <- stats_style$colours


  ## Tab 02 - Choice of the distribution -------------------------------------

  output$stats_design_formula_inline <- renderText({
    if (stats_use_tank()) " + random effect of Tank" else ""
  })

  stats_choice <- reactive({
    v <- stats_current_variable()
    tryCatch(
      stats_model_choice(stats_clean_data(), v, stats_use_tank()),
      error = function(e) list(error = conditionMessage(e))
    )
  })

  output$stats_choice_table <- renderDT({
    ch <- stats_choice()
    req(is.null(ch$error))
    stats_simple_dt(ch$table, integer_columns = "N residuals beyond \u00b1 2.5")
  })

  output$stats_choice_suggestion <- renderUI({
    ch <- stats_choice()
    if (!is.null(ch$error)) return(p(class = "warning-text", ch$error))
    div(class = "formula-box", p(strong("Suggestion: "), ch$suggestion$text))
  })

  output$stats_choice_plot <- renderPlot({
    ch <- stats_choice()
    req(is.null(ch$error))
    hover_capture(session, "stats_choice_plot", stats_plot_model_choice(ch, stats_colours()))
  })

  hover_tooltip_server(input, output, session, "stats_choice_plot")
  figure_download_server(
    input, output, "stats_choice_plot_dl",
    draw = function() {
      ch <- stats_choice()
      req(is.null(ch$error))
      stats_plot_model_choice(ch, stats_colours(), title = paste0(ch$label, ": diagnostic plots of the two distributions"))
    },
    file_stem = function() paste0("BEATOX_model_diagnostics_", input$stats_variable),
    width = 15, height = function() 1 + 5 * max(1, length(Filter(function(o) isTRUE(o$ok), stats_choice()$fits)))
  )

  # The radio button and the justification show the stored values of
  # the selected variable; editing them stores the new values.
  observeEvent(input$stats_variable, {
    v <- input$stats_variable
    if (!is.null(v) && v %in% names(stats_families())) {
      updateRadioButtons(session, "stats_family", selected = stats_families()[[v]])
      updateTextAreaInput(session, "stats_family_justification", value = stats_justifications()[[v]])
    }
    tx <- isolate(stats_texts())
    for (i in names(tx)) {
      if (!is.null(v) && v %in% names(tx[[i]])) {
        updateTextInput(session, i, value = tx[[i]][[v]])
      }
    }
  })

  # The titles of the graph are stored for the selected variable
  lapply(STATS_TEXT_INPUTS, function(i) {
    observeEvent(input[[i]], {
      v <- input$stats_variable
      tx <- stats_texts()
      if (!is.null(v) && i %in% names(tx) && v %in% names(tx[[i]]) &&
          tx[[i]][[v]] != input[[i]]) {
        tx[[i]][[v]] <- input[[i]]
        stats_texts(tx)
      }
    }, ignoreInit = TRUE)
  })

  stats_text_of <- function(i, v) {
    tx <- stats_texts()
    if (!is.null(v) && i %in% names(tx) && v %in% names(tx[[i]])) tx[[i]][[v]] else ""
  }

  observeEvent(input$stats_family, {
    v <- input$stats_variable
    f <- stats_families()
    if (!is.null(v) && v %in% names(f) && f[[v]] != input$stats_family) {
      f[[v]] <- input$stats_family
      stats_families(f)
    }
  })

  observeEvent(input$stats_family_justification, {
    v <- input$stats_variable
    j <- stats_justifications()
    if (!is.null(v) && v %in% names(j) && j[[v]] != input$stats_family_justification) {
      j[[v]] <- input$stats_family_justification
      stats_justifications(j)
    }
  })

  output$stats_family_status <- renderUI({
    v <- stats_current_variable()
    fam <- stats_family_of(v)
    just <- stats_justifications()[[v]]
    if (fam == STATS_DEFAULT_FAMILY) {
      p(class = "success-text", span("Default model used (", .noWS = "after"), STATS_FAMILY_LABELS[[fam]], span(").", .noWS = "before"))
    } else if (!nzchar(trimws(just))) {
      p(class = "warning-text",
        "Deviation from the default Gamma model without justification: please document the reason.")
    } else {
      p("Deviation from the default model, justified: ", em(just))
    }
  })


  ## Tab 03 - Comparison of the conditions -----------------------------------

  stats_result <- reactive({
    stats_run(stats_clean_data(), stats_current_variable())
  })

  stats_ok_result <- reactive({
    res <- stats_result()
    req(isTRUE(res$ok))
    res
  })

  stats_all_results <- reactive({
    imp <- stats_imported()
    req(imp)
    data <- stats_clean_data()
    setNames(lapply(imp$variables, function(v) stats_run(data, v)), imp$variables)
  })

  output$stats_decision <- renderUI({
    imp <- stats_imported()
    if (is.null(imp)) return(p(class = "warning-text", "Import a data table in tab 01. Data Import first."))
    res <- stats_result()
    if (!isTRUE(res$ok)) return(p(class = "warning-text", "Analysis not possible: ", res$message))

    alpha <- res$alpha
    p_global <- res$global$`p value`
    significant <- !is.na(p_global) && p_global < alpha

    div(
      class = "formula-box",
      p(
        strong(res$label), span(": ", .noWS = "before"), res$model_label, span(". ", .noWS = "before"), res$n_total, " biological replicates",
        if (res$use_tank) paste0(" in ", res$n_units, " tanks") else "", span(" (", .noWS = "after"),
        paste0(res$levels, ": ",
               if (res$use_tank) paste0(res$tanks_i, " tanks, ") else "",
               res$n_i, " biological replicates", collapse = "; "), span(").", .noWS = "before")
      ),
      div(
        class = "formula",
        paste0("Global test: ",
               stats_F_text(res$global$F, res$global$`df (numerator)`, res$global$`df (denominator)`),
               ", ", stats_p_text(p_global), " (", res$global$Significance, ")")
      ),
      p(
        class = if (significant) "success-text" else "",
        if (significant) paste0("p < ", alpha, ": significant effect of the group.")
        else paste0("p \u2265 ", alpha, ": no significant effect of the group.")
      ),
      tags$ul(
        tags$li(strong("Significant comparisons: "), stats_significant_pairs_text(res)),
        tags$li(
          strong("Effect size: "),
          paste0(
            "the group explains ", stats_pct_text(100 * res$r2_marginal),
            "% of the total variance (R\u00b2 marginal = ", stats_pct_text(res$r2_marginal), ")",
            if (!is.na(res$icc)) paste0("; tanks account for ", stats_pct_text(100 * res$icc),
                                        "% of the variance not explained by the group (ICC = ",
                                        stats_pct_text(res$icc), ")") else "",
            "."
          )
        ),
        if (!is.null(res$permutation)) {
          tags$li(strong("Permutation test (robustness): "), stats_p_text(res$permutation$global$`p value`))
        },
        if (!is.null(res$variability)) {
          tags$li(strong("Inter-individual variability: "),
                  stats_p_text(res$variability$global$`p value`), " (see tab 04. Inter-individual variability)")
        }
      ),
      {
        n_sig <- sum(res$pairwise$`Significant difference` == "Yes")
        if (significant && n_sig == 0) {
          p(class = "warning-text",
            "Note: the global test is significant but no pairwise comparison is: the ",
            "groups differ overall, but no single comparison is strong enough after ",
            "correction for multiple comparisons.")
        } else if (!significant && n_sig > 0) {
          p(class = "warning-text",
            "Note: the global test is not significant but ", n_sig, " pairwise ",
            "comparison(s) are: the effect is limited to some groups and diluted in ",
            "the global test. Interpret with caution; the option 'Show the differences only if ",
            "the global test is significant' hides them on the graph.")
        }
      },
      if (length(res$notes) > 0) {
        tags$ul(lapply(res$notes, function(n) tags$li(class = "warning-text", n)))
      }
    )
  })

  output$stats_plot_legend <- renderUI({
    ci <- paste0(round(100 * (1 - stats_alpha_value())), "%")
    p(
      if (identical(input$stats_plot_type, "box")) {
        "Boxes: median and interquartile range of the individual values; whiskers: most extreme values within 1.5 \u00d7 interquartile range of the box. "
      } else {
        paste0("Colored point and bar: mean of each group estimated by the model and its ", ci,
               " confidence interval. ")
      },
      if (isTRUE(input$stats_show_points)) "Small points: individual values (biological replicates). " else "",
      if (stats_ok_result()$k == 2) {
        "Bracket: comparison of the two groups (* p < 0.05, ** p < 0.01, *** p < 0.001; ns: not significant)."
      } else if (identical(input$stats_comparisons, "all")) {
        paste0(
          "Letters: two groups sharing a letter are not significantly different (adjusted p-values); ",
          if (identical(stats_letter_order(), "groups")) "the first group gets the letter 'a'." else
            "the group with the highest estimated mean gets the letter 'a'."
        )
      } else {
        "Stars: difference with the reference group (adjusted p-values; * p < 0.05, ** p < 0.01, *** p < 0.001; ns: not significant)."
      }
    )
  })

  stats_letter_order <- function() {
    if (identical(input$stats_letter_order, "groups")) "groups" else "mean"
  }

  # Same function for the graph on screen and every exported graph, so
  # that the exports reproduce exactly the options chosen by the user.
  stats_draw_boxplot <- function(res, show_stats = TRUE, show_x_title = TRUE) {
    stats_plot_boxplot(
      res,
      y_label = stats_text_of("stats_y_label", res$variable),
      show_points = isTRUE(input$stats_show_points),
      show_brackets = isTRUE(input$stats_show_brackets),
      type = if (is.null(input$stats_plot_type)) "dots" else input$stats_plot_type,
      protected = isTRUE(input$stats_protected),
      letter_order = stats_letter_order(),
      colours = stats_colours(),
      title = stats_text_of("stats_title", res$variable),
      subtitle = stats_text_of("stats_subtitle", res$variable),
      x_label = stats_text_of("stats_x_label", res$variable),
      show_stats = graph_show_stats(input$stats_show_stats) && !identical(show_stats, FALSE),
      style = stats_style$style(),
      show_x_title = show_x_title
    )
  }

  output$stats_boxplot <- renderPlot(
    hover_capture(session, "stats_boxplot", stats_draw_boxplot(stats_ok_result()))
  )

  hover_tooltip_server(input, output, session, "stats_boxplot")

  figure_download_server(
    input, output, "stats_boxplot_dl",
    draw = function() stats_draw_boxplot(stats_ok_result()),
    file_stem = function() paste0("BEATOX_statistical_models_", input$stats_variable)
  )

  output$stats_descriptive_table <- renderDT({
    stats_simple_dt(stats_ok_result()$descriptive, integer_columns = c("N tanks", "N biological replicates"))
  })

  output$stats_global_table <- renderDT(
    stats_simple_dt(stats_ok_result()$global, integer_columns = c("df (numerator)", "df (denominator)"))
  )

  output$stats_comparison_method <- renderUI(p(em(stats_ok_result()$comparison_method)))

  # sortable by clicking on the headers (numbers kept numeric)
  output$stats_pairwise_table <- renderDT({
    df <- group_column_names(stats_ok_result()$pairwise |> select(-Group_1, -Group_2))
    for (col in names(df)) if (is.numeric(df[[col]])) df[[col]] <- signif(df[[col]], 4)
    datatable(df, options = list(dom = if (nrow(df) > 100) "tip" else "t", scrollX = TRUE, ordering = TRUE,
                                 pageLength = 100, order = list()), rownames = FALSE)
  })

  output$stats_robustness_ui <- renderUI({
    if (!isTRUE(input$stats_robustness)) return(NULL)
    res <- stats_ok_result()
    if (is.null(res$permutation)) {
      return(p(class = "warning-text", "The permutation test could not be computed."))
    }
    impossible <- res$permutation$pairwise$`p minimum possible` >= res$alpha
    tagList(
      h3("Robustness check: permutation test"),
      p(
        "Distribution-free test (no assumption on the distribution; exchangeable experimental units): ",
        if (res$use_tank) "whole tanks are exchanged between groups (individuals stay in their tank). "
        else "individuals are exchanged between groups. ",
        "If it agrees with the model, the conclusion does not depend on the chosen distribution."
      ),
      DTOutput("stats_permutation_global_table"),
      br(),
      DTOutput("stats_permutation_pairwise_table"),
      if (any(impossible)) {
        p(class = "warning-text",
          "For ", sum(impossible), " comparison(s), there are too few experimental units for this test to ",
          "ever reach p < ", res$alpha, " ('p minimum possible'): only the model can detect a ",
          "difference with so few experimental units.")
      }
    )
  })

  output$stats_permutation_global_table <- renderDT({
    res <- stats_ok_result()
    req(res$permutation)
    stats_simple_dt(res$permutation$global, integer_columns = "N units")
  })

  output$stats_permutation_pairwise_table <- renderDT({
    res <- stats_ok_result()
    req(res$permutation)
    stats_simple_dt(res$permutation$pairwise, integer_columns = "Possible allocations")
  })


  ## Values, potential outliers, removal / undo, sensitivity -----------------

  stats_values_current <- reactive({
    v <- stats_current_variable()
    d <- stats_clean_data()
    df <- data.frame(
      Row_ID = d$Row_ID, Sample = d$Sample, Condition = as.character(d$Condition),
      Tank = d$Tank, Value = d[[v]], stringsAsFactors = FALSE
    )
    df <- df[!is.na(df$Value), , drop = FALSE]
    res <- stats_result()
    if (isTRUE(res$ok)) {
      r <- res$residuals
      idx <- match(df$Row_ID, r$Row_ID)
      df$`Quantile residual` <- r$Residual[idx]
      df$`Potential outlier` <- ifelse(!is.na(idx) & r$Extreme[idx], "Yes", "")
    }
    if (!isTRUE(stats_imported()$has_tank)) df$Tank <- NULL
    df
  })

  output$stats_values_table <- renderDT({
    df <- stats_values_current()
    datatable(
      format_table_sig4(group_column_names(df |> select(-Row_ID))),
      selection = list(mode = "multiple"),
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE
    )
  })

  stats_push_history <- function() {
    h <- stats_excluded_history()
    h[[length(h) + 1L]] <- stats_excluded()
    stats_excluded_history(h)
  }

  observeEvent(input$stats_remove_values, {
    df <- stats_values_current()
    selected <- input$stats_values_table_rows_selected
    if (length(selected) == 0) {
      showNotification("Select at least one value to remove.", type = "warning")
      return()
    }
    reason <- trimws(input$stats_removal_reason)
    if (!nzchar(reason)) {
      showNotification(
        "Please give the biological or technical reason for the removal (it is recorded in the export).",
        type = "warning", duration = 8
      )
      return()
    }
    removed <- df[selected, , drop = FALSE]
    remaining <- df[-selected, , drop = FALSE]
    conditions <- unique(df$Condition)
    use_tank <- stats_use_tank()
    all_data <- stats_clean_data()
    units_left <- vapply(conditions, function(cn) {
      sel <- remaining$Condition == cn
      if (use_tank) length(unique(all_data$Tank[all_data$Row_ID %in% remaining$Row_ID[sel]])) else sum(sel)
    }, integer(1))
    if (any(units_left < 2)) {
      showNotification(
        paste0("This removal is not possible: each group must keep at least ",
               if (use_tank) "values in 2 tanks" else "2 values",
               " (", paste(conditions[units_left < 2], collapse = ", "), ")."),
        type = "error", duration = 8
      )
      return()
    }
    stats_push_history()
    stats_excluded(rbind(
      stats_excluded(),
      data.frame(Row_ID = removed$Row_ID, Variable = input$stats_variable, Reason = reason,
                 stringsAsFactors = FALSE)
    ))
    updateTextInput(session, "stats_removal_reason", value = "")
    showNotification(
      paste0(length(selected), " value(s) removed from the analysis of ",
             stats_biomarker_label(input$stats_variable), ". Use 'Undo last removal' to restore them."),
      type = "message"
    )
  })

  observeEvent(input$stats_undo_values, {
    h <- stats_excluded_history()
    if (length(h) == 0) {
      showNotification("There is no removal to undo.", type = "warning")
      return()
    }
    stats_excluded(h[[length(h)]])
    stats_excluded_history(h[-length(h)])
    showNotification("Last removal has been undone.", type = "message")
  })

  observeEvent(input$stats_restore_values, {
    req(input$stats_variable)
    cur <- stats_excluded()
    if (!any(cur$Variable == input$stats_variable)) {
      showNotification("No removed values for this variable.", type = "warning")
      return()
    }
    stats_push_history()
    stats_excluded(cur[cur$Variable != input$stats_variable, , drop = FALSE])
    showNotification(paste0("All values of ", stats_biomarker_label(input$stats_variable), " restored."),
                     type = "message")
  })

  stats_sensitivity <- reactive({
    v <- stats_current_variable()
    n_removed <- sum(stats_excluded()$Variable == v)
    if (n_removed == 0) return(NULL)
    res_all <- stats_run(stats_imported()$data, v, robustness = FALSE)
    res_cur <- stats_run(stats_clean_data(), v, robustness = FALSE)
    row <- function(res, label) {
      if (!isTRUE(res$ok)) {
        return(data.frame(Analysis = label, `N biological replicates` = NA_integer_, F = NA_real_,
                          `df (numerator)` = NA_integer_, `df (denominator)` = NA_integer_,
                          `p value` = NA_real_, `Significant comparisons` = res$message,
                          check.names = FALSE, stringsAsFactors = FALSE))
      }
      data.frame(Analysis = label, `N biological replicates` = res$n_total, F = res$global$F,
                 `df (numerator)` = res$global$`df (numerator)`, `df (denominator)` = res$global$`df (denominator)`,
                 `p value` = res$global$`p value`, `Significant comparisons` = stats_significant_pairs_text(res),
                 check.names = FALSE, stringsAsFactors = FALSE)
    }
    rbind(row(res_all, "All values"), row(res_cur, paste0("Without the ", n_removed, " removed value(s)")))
  })

  output$stats_sensitivity_ui <- renderUI({
    if (is.null(stats_sensitivity())) return(NULL)
    tagList(
      h3("Sensitivity analysis"),
      p("Results with and without the removed values. If the conclusion changes, report both analyses and the reason for the removal."),
      DTOutput("stats_sensitivity_table"),
      br()
    )
  })

  output$stats_sensitivity_table <- renderDT({
    df <- stats_sensitivity()
    req(df)
    stats_simple_dt(df, integer_columns = c("N biological replicates", "df (numerator)", "df (denominator)"))
  })

  stats_excluded_detail <- reactive({
    imp <- stats_imported()
    req(imp)
    ex <- stats_excluded()
    if (nrow(ex) == 0) {
      return(data.frame(`Variable` = character(0), Sample = character(0), Condition = character(0),
                        Value = numeric(0), Reason = character(0), check.names = FALSE))
    }
    d <- imp$data
    idx <- match(ex$Row_ID, d$Row_ID)
    out <- data.frame(
      `Variable` = stats_biomarker_label(ex$Variable),
      Sample = d$Sample[idx],
      Condition = as.character(d$Condition[idx]),
      Tank = d$Tank[idx],
      Value = unname(mapply(function(v, i) d[[v]][i], ex$Variable, idx)),
      Reason = ex$Reason,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    if (!imp$has_tank) out$Tank <- NULL
    out
  })

  output$stats_excluded_table <- renderDT({
    datatable(format_table_sig4(group_column_names(stats_excluded_detail())), options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE)
  })


  ## Tab 04 - Variability ----------------------------------------------------

  output$stats_variability_ui <- renderUI({
    res <- stats_ok_result()
    v <- res$variability
    if (is.null(v)) return(p(class = "warning-text", "The variability analysis could not be computed."))
    p_v <- v$global$`p value`
    div(
      class = "formula-box",
      p(strong("Global test: "), v$global$Test),
      div(class = "formula",
          paste0(stats_chi2_text(v$global[["Chi\u00b2"]], v$global$df), ", ",
                 stats_p_text(p_v), " (", v$global$Significance, ")")),
      p(
        class = if (!is.na(p_v) && p_v < res$alpha) "success-text" else "",
        if (!is.na(p_v) && p_v < res$alpha) "The inter-individual variability differs between groups."
        else "No significant difference in inter-individual variability between groups."
      ),
      if (length(v$notes) > 0) tags$ul(lapply(v$notes, function(n) tags$li(class = "warning-text", n)))
    )
  })

  output$stats_variability_table <- renderDT({
    v <- stats_ok_result()$variability
    req(v)
    stats_simple_dt(v$table, integer_columns = c("N biological replicates", names(v$table)[grepl("^df for", names(v$table))]))
  })

  output$stats_variability_plot <- renderPlot({
    hover_capture(session, "stats_variability_plot",
                  stats_plot_variability_conditions(stats_ok_result(), stats_colours()))
  })

  hover_tooltip_server(input, output, session, "stats_variability_plot")
  figure_download_server(
    input, output, "stats_variability_plot_dl",
    draw = function() stats_plot_variability_conditions(stats_ok_result(), stats_colours()),
    file_stem = function() paste0("BEATOX_variability_", input$stats_variable),
    width = 10, height = 7
  )

  output$stats_variability_method <- renderUI({
    v <- stats_ok_result()$variability
    req(v)
    p(em(v$method))
  })

  output$stats_variability_ratio_table <- renderDT({
    v <- stats_ok_result()$variability
    req(v)
    df <- v$ratios
    df$Group_1 <- NULL
    df$Group_2 <- NULL
    rownames(df) <- NULL
    stats_simple_dt(df)
  })


  ## Tab 05 - Summary, model log, flagged individuals ------------------------

  stats_summary <- reactive({
    results <- stats_all_results()
    df <- bind_rows(lapply(names(results), function(v) stats_summary_row(results[[v]], v)))
    if (isTRUE(input$stats_fdr)) {
      pos <- which(names(df) == "p value")
      df <- as.data.frame(df, check.names = FALSE)
      bh <- data.frame(`p value (BH-adjusted across variables)` = stats::p.adjust(df$`p value`, method = "BH"),
                       check.names = FALSE)
      df <- cbind(df[, seq_len(pos), drop = FALSE], bh, df[, -seq_len(pos), drop = FALSE])
    }
    if (!isTRUE(input$stats_robustness)) df$`p (permutation)` <- NULL
    as.data.frame(df, check.names = FALSE)
  })

  output$stats_summary_table <- renderDT({
    stats_simple_dt(stats_summary(), integer_columns = c("N biological replicates", "N experimental units", "df (numerator)", "df (denominator)"))
  })

  stats_model_log <- reactive({
    imp <- stats_imported()
    req(imp)
    data <- stats_clean_data()
    fams <- stats_families()
    justs <- stats_justifications()
    ex <- stats_excluded()
    bind_rows(lapply(imp$variables, function(v) {
      ch <- tryCatch(stats_model_choice(data, v, stats_use_tank()), error = function(e) NULL)
      get_ind <- function(fam, col) {
        if (is.null(ch)) return(NA)
        ch$table[[col]][ch$table$Distribution == STATS_FAMILY_LABELS[[fam]]]
      }
      data.frame(
        `Variable` = stats_biomarker_label(v),
        `Default distribution` = STATS_FAMILY_LABELS[[STATS_DEFAULT_FAMILY]],
        `Distribution used` = STATS_FAMILY_LABELS[[fams[[v]]]],
        Deviation = ifelse(fams[[v]] == STATS_DEFAULT_FAMILY, "No", "Yes"),
        Justification = justs[[v]],
        `AIC Gamma` = get_ind("gamma", "AIC"),
        `AIC Gaussian` = get_ind("gaussian", "AIC"),
        `Clear misfit Gamma` = get_ind("gamma", "Clear misfit"),
        `Clear misfit Gaussian` = get_ind("gaussian", "Clear misfit"),
        `Tank effect` = if (!imp$has_tank) "No Tank column" else if (isTRUE(input$stats_ignore_tank)) "Ignored" else "Random effect",
        `Dispersion` = if (identical(input$stats_variance_model, "condition")) "One per group" else "Common",
        `Values removed` = sum(ex$Variable == v),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }))
  })

  output$stats_model_log_table <- renderDT(stats_simple_dt(as.data.frame(stats_model_log()), integer_columns = "Values removed"))

  output$stats_profile_table <- renderDT({
    stats_simple_dt(
      stats_individual_profile(stats_all_results(), isTRUE(stats_imported()$has_tank)),
      integer_columns = "N variables flagged", page_length = 25
    )
  })

  ## Graph export (tab 06): PDF or ZIP of PNG files at 300 DPI --------------
  # Every graph is drawn with the same functions and the same
  # settings as on screen: distribution of each variable,
  # removed values, reference, comparisons, graph options, Y-axis
  # label of each variable and colors.

  stats_graph_list <- function(types) {
    imp <- stats_imported()
    req(imp)
    results <- stats_all_results()
    data <- stats_clean_data()
    colours <- stats_colours()
    use_tank <- stats_use_tank()
    out <- list()
    for (v in imp$variables) {
      res <- results[[v]]
      tag <- gsub("[^A-Za-z0-9]+", "_", stats_biomarker_label(v))
      if ("diagnostic" %in% types) {
        ch <- tryCatch(stats_model_choice(data, v, use_tank), error = function(e) NULL)
        if (!is.null(ch)) {
          out[[length(out) + 1]] <- list(
            name = paste0(tag, "_1_diagnostic_plots"), width = 18, height = 12.8,
            draw = local({ c0 <- ch; function() {
              stats_plot_model_choice(c0, colours, title = paste0(c0$label, ": diagnostic plots of the two distributions"))
            } })
          )
        }
      }
      if ("main" %in% types && isTRUE(res$ok)) {
        out[[length(out) + 1]] <- list(
          name = paste0(tag, "_2_comparison"), width = 10, height = 8,
          draw = local({ r <- res; function() stats_draw_boxplot(r) })
        )
      }
      if ("variability" %in% types && isTRUE(res$ok) && !is.null(res$variability)) {
        out[[length(out) + 1]] <- list(
          name = paste0(tag, "_3_variability"), width = 10, height = 8,
          draw = local({ r <- res; function() stats_plot_variability_conditions(r, colours) })
        )
      }
    }
    out
  }

  output$stats_download_graphs_pdf <- downloadHandler(
    filename = function() paste0("BEATOX_graphs_", Sys.Date(), ".pdf"),
    content = function(file) {
      types <- input$stats_export_graphs
      if (length(types) == 0) {
        showNotification("Select at least one type of graph.", type = "warning")
      }
      req(length(types) > 0)
      graphs <- stats_graph_list(types)
      if (length(graphs) == 0) {
        showNotification("No graph could be drawn (import and analyze a data table first).", type = "warning")
      }
      req(length(graphs) > 0)
      # Each graph is drawn in its own PDF page, at its own size (the
      # same size as the PNG files), then the pages are combined into
      # a single PDF file.
      folder <- tempfile("biomarker_pdf_")
      dir.create(folder)
      pages <- character(0)
      for (i in seq_along(graphs)) {
        g <- graphs[[i]]
        path <- file.path(folder, sprintf("%03d.pdf", i))
        grDevices::pdf(path, width = g$width, height = g$height)
        tryCatch(g$draw(), finally = grDevices::dev.off())
        pages <- c(pages, path)
      }
      qpdf::pdf_combine(pages, output = file)
    }
  )

  output$stats_download_graphs_png <- downloadHandler(
    filename = function() paste0("BEATOX_graphs_PNG_300dpi_", Sys.Date(), ".zip"),
    content = function(file) {
      types <- input$stats_export_graphs
      if (length(types) == 0) {
        showNotification("Select at least one type of graph.", type = "warning")
      }
      req(length(types) > 0)
      graphs <- stats_graph_list(types)
      if (length(graphs) == 0) {
        showNotification("No graph could be drawn (import and analyze a data table first).", type = "warning")
      }
      req(length(graphs) > 0)
      folder <- file.path(tempfile("biomarker_graphs_"), paste0("BEATOX_graphs_", Sys.Date()))
      dir.create(folder, recursive = TRUE)
      for (g in graphs) {
        path <- file.path(folder, paste0(g$name, ".png"))
        grDevices::png(path, width = round(g$width * 300), height = round(g$height * 300), res = 300)
        tryCatch(g$draw(), finally = grDevices::dev.off())
      }
      zip::zipr(file, folder)
    },
    contentType = "application/zip"
  )


  ## Tab 06 - Figure composer -------------------------------------------------

  figure_composer_server(
    input, output, session, "stats_",
    responses = reactive({
      all <- stats_all_results()
      ok <- names(all)[vapply(all, function(r) isTRUE(r$ok), logical(1))]
      stats::setNames(ok, stats_biomarker_label(ok))
    }),
    spec_of = function(v) {
      stats_graph_spec(stats_all_results()[[v]], show_brackets = !identical(input$stats_show_brackets, FALSE),
                       protected = isTRUE(input$stats_protected),
                       letter_order = stats_letter_order())
    },
    conditions = stats_all_conditions,
    file_stem = "BEATOX_statistical_models_figure"
  )


  ## Tab 07 - Export ---------------------------------------------------------

  output$stats_download_results <- downloadHandler(
    filename = function() paste0("BEATOX_statistics_", Sys.Date(), ".xlsx"),
    content = function(file) {
      req(input$stats_export_sheets)
      wb <- createWorkbook()
      skipped <- character(0)
      sel <- input$stats_export_sheets
      imp <- stats_imported()

      add_sheet <- function(name, df) {
        df <- group_column_names(df)
        addWorksheet(wb, name)
        writeData(wb, name, df)
      }
      stack_results <- function(extract) {
        results <- stats_all_results()
        bind_rows(lapply(results, function(res) {
          if (!isTRUE(res$ok)) return(NULL)
          df <- extract(res)
          if (is.null(df) || nrow(df) == 0) return(NULL)
          rownames(df) <- NULL
          cbind(`Variable` = res$label, Distribution = STATS_FAMILY_LABELS[[res$family]], df,
                stringsAsFactors = FALSE)
        }))
      }

      if (is.null(imp)) {
        skipped <- c(skipped, "all sheets (no data table imported)")
      } else {
        if ("data" %in% sel) {
          df <- imp$data |> select(-Row_ID)
          df$Condition <- as.character(df$Condition)
          if (!imp$has_tank) df$Tank <- NULL
          add_sheet("Imported Data", df)
        }
        if ("design" %in% sel) {
          add_sheet("Experimental Design", stats_design_summary(stats_clean_data(), imp$variables, imp$has_tank))
        }
        if ("replaced" %in% sel) {
          if (nrow(imp$replaced) == 0) skipped <- c(skipped, "Invalid Values (none)")
          else add_sheet("Invalid Values", imp$replaced)
        }
        if ("excluded" %in% sel) {
          ex <- stats_excluded_detail()
          if (nrow(ex) == 0) skipped <- c(skipped, "Removed Values (none)")
          else add_sheet("Removed Values", round_numeric(ex))
        }
        if ("modellog" %in% sel) add_sheet("Model Log", round_numeric(as.data.frame(stats_model_log()), digits = 3))
        if ("summary" %in% sel) add_sheet("Summary", round_numeric(stats_summary(), digits = 6))
        if ("descriptive" %in% sel) {
          add_sheet("Descriptives and Estimates", round_numeric(stack_results(function(r) r$descriptive)))
        }
        if ("global" %in% sel) {
          add_sheet("Global Tests", round_numeric(stack_results(function(r) r$global), digits = 6))
        }
        if ("pairwise" %in% sel) {
          add_sheet("Pairwise Comparisons",
                    round_numeric(stack_results(function(r) r$pairwise |> select(-Group_1, -Group_2)), digits = 6))
        }
        if ("permutation" %in% sel) {
          if (!isTRUE(input$stats_robustness)) {
            skipped <- c(skipped, "Permutation Tests (not activated)")
          } else {
            add_sheet("Permutation Global", round_numeric(stack_results(function(r) r$permutation$global), digits = 6))
            add_sheet("Permutation Pairwise", round_numeric(stack_results(function(r) r$permutation$pairwise), digits = 6))
          }
        }
        if ("variability" %in% sel) {
          add_sheet("Variability per Group", round_numeric(stack_results(function(r) r$variability$table), digits = 6))
          add_sheet("Variability Tests", round_numeric(stack_results(function(r) r$variability$global), digits = 6))
          add_sheet("Variability Ratios", round_numeric(stack_results(function(r) r$variability$ratios), digits = 6))
        }
        if ("profile" %in% sel) {
          add_sheet("Individuals Flagged", stats_individual_profile(stats_all_results(), imp$has_tank))
        }
        if ("parameters" %in% sel) {
          add_sheet("Analysis Parameters", flag_defaults(data.frame(
            Parameter = c(
              "Application", "Data file", "Design",
              "Model", "Distribution (default)", "Choice of the distribution",
              "Degrees of freedom", "Tests", "Comparisons", "Effect sizes",
              "Potential outliers", "Robustness check", "Inter-individual variability",
              "Correction across variables", "Significance threshold", "R packages"
            ),
            Value = c(
              STATS_APP_VERSION, imp$file_name,
              if (!imp$has_tank) "No Tank column: individuals (biological replicates) are the experimental units"
              else if (isTRUE(input$stats_ignore_tank)) "Tank column present but tank effect IGNORED (individuals treated as independent experimental units)"
              else "Tank as random effect (tanks are the experimental units)",
              "Generalized linear (mixed) model: Variable ~ Condition (+ (1 | Tank))",
              "Gamma with log link for continuous, strictly positive variables (Gaussian as documented alternative)",
              "Pre-specified default; deviation only for a clear misfit shown by randomized quantile residuals, documented in the Model Log",
              "Level of the experimental units: Ntanks - Nconditions, or Nindividuals - Nconditions without tanks",
              "Wald F test of the group effect; two-sided Wald t tests",
              if (identical(input$stats_comparisons, "all")) "All pairs, Tukey adjustment"
              else paste0("Each group vs '", input$stats_reference, "', Holm adjustment"),
              "% change vs reference with CI; R\u00b2 marginal/conditional and ICC",
              paste0("Quantile residual beyond \u00b1 ", STATS_EXTREME_RESIDUAL, "; removal optional, only for documented biological/technical reasons"),
              if (isTRUE(input$stats_robustness)) paste0("Permutation test of whole tanks (or individuals): exact test (all the allocations) when there are at most ", format(STATS_MAX_EXACT, big.mark = " "), " possible allocations, otherwise ", STATS_N_PERMUTATIONS, " random permutations (seed ", STATS_PERMUTATION_SEED, ")") else "Not performed",
              "One dispersion per group vs common dispersion (likelihood ratio test); CV (Gamma) or SD (Gaussian) ratios vs reference, Holm",
              if (isTRUE(input$stats_fdr)) "Benjamini-Hochberg FDR across variables" else "None",
              as.character(stats_alpha_value()),
              paste0("glmmTMB ", as.character(utils::packageVersion("glmmTMB")))
            ),
            stringsAsFactors = FALSE
          ), list("Significance threshold" = STATS_DEFAULT_ALPHA, "Robustness check" = "Not performed", "Correction across variables" = "None")))
        }
      }

      if (length(skipped) > 0 || length(names(wb)) == 0) {
        add_sheet("Notes", data.frame(
          Note = if (length(skipped) > 0) paste0("Sheet not exported: ", skipped) else "No sheet selected.",
          stringsAsFactors = FALSE
        ))
      }
      for (sheet_name in names(wb)) setColWidths(wb, sheet = sheet_name, cols = 1:25, widths = "auto")
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  ## Settings of the analysis, for the R code module, and results ------------
  # shared with the IBR-T module

  log_register(log, "stats", function() {
    imp <- stats_imported()
    if (is.null(imp)) return(NULL)
    ex <- stats_excluded()
    fams <- stats::setNames(vapply(imp$variables, stats_family_of, character(1)), imp$variables)
    justs <- stats_justifications()
    list(
      file = imp$file_name,
      reference = input$stats_reference,
      families = fams,
      justifications = stats::setNames(
        vapply(imp$variables, function(v) if (v %in% names(justs) && nzchar(justs[[v]])) justs[[v]] else "(no justification given)", character(1)),
        imp$variables
      ),
      comparisons = if (is.null(input$stats_comparisons)) "reference" else input$stats_comparisons,
      alpha = stats_alpha_value(),
      robustness = isTRUE(input$stats_robustness),
      ignore_tank = isTRUE(input$stats_ignore_tank),
      variance_model = if (is.null(input$stats_variance_model)) "common" else input$stats_variance_model,
      exclusions = if (nrow(ex) == 0) NULL else data.frame(
        Row_ID = ex$Row_ID,
        Sample = imp$data$Sample[match(ex$Row_ID, imp$data$Row_ID)],
        Variable = ex$Variable,
        Reason = if ("Reason" %in% names(ex)) as.character(ex$Reason) else "",
        stringsAsFactors = FALSE
      ),
      fdr = isTRUE(input$stats_fdr)
    )
  })

  list(
    imported = stats_imported,
    all_results = stats_all_results,
    reference = reactive(input$stats_reference),
    alpha = stats_alpha_value,
    colours = stats_colours
  )
}
