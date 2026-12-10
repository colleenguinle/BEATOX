#' Server logic of the Multivariate analyses module.
#' @noRd
multi_server <- function(input, output, session, example = FALSE, log = NULL) {

  multi_imported <- reactiveVal(NULL)
  multi_perm_result <- reactiveVal(NULL)
  multi_perm_message <- reactiveVal(NULL)
  multi_ibr_result <- reactiveVal(NULL)
  multi_ibr_message <- reactiveVal(NULL)

  output$multi_has_data <- reactive(!is.null(multi_imported()))
  outputOptions(output, "multi_has_data", suspendWhenHidden = FALSE)

  multi_groups <- reactive({
    imp <- multi_imported()
    if (is.null(imp)) character(0) else levels(imp$data$Condition)
  })


  ## Tab 01 - Data import ----------------------------------------------------

  multi_set_data <- function(result, notify = TRUE) {
    multi_imported(result)
    multi_perm_result(NULL)
    multi_ibr_result(NULL)
    if (is.null(result)) {
      updateSelectizeInput(session, "multi_variables", choices = character(0))
      return(invisible(NULL))
    }
    vars <- result$variables
    updateSelectizeInput(session, "multi_variables", choices = setNames(vars, stats_biomarker_label(vars)), selected = vars)
    groups <- levels(result$data$Condition)
    for (g_id in c("multi_cor_group", "multi_pca_group", "multi_heat_group")) {
      updateSelectizeInput(session, g_id, choices = groups, selected = groups)
    }
    updateSelectInput(session, "multi_perm_reference", choices = groups, selected = groups[1])
    updateSelectizeInput(session, "multi_ibr_inhibited", choices = setNames(vars, stats_biomarker_label(vars)),
                         selected = character(0))
    updateSelectInput(session, "multi_ibr_reference",
                      choices = c("None (original IBR)" = "none", setNames(groups, groups)), selected = groups[1])
    if (notify) showNotification("Data table imported.", type = "message")
  }

  multi_read <- function(path, name) {
    out <- stats_prepare_data(stats_read_table(path, name), positive_only = !identical(input$multi_positive_only, FALSE))
    out$file_name <- name
    out
  }

  observeEvent(input$multi_data_file, {
    file <- input$multi_data_file
    req(file)
    result <- tryCatch(
      multi_read(file$datapath, file$name),
      error = function(e) {
        showNotification(paste0("Import failed: ", conditionMessage(e)), type = "error", duration = 12)
        NULL
      }
    )
    multi_set_data(result)
  })

  # a change of the option on the negative values: same file read again
  observeEvent(input$multi_positive_only, {
    file <- input$multi_data_file
    imp <- multi_imported()
    if (is.null(imp)) return()
    path <- if (!is.null(file)) file$datapath else beatox_example_file(EXAMPLE_SETTINGS$stats_file)
    name <- if (!is.null(file)) file$name else basename(path)
    result <- tryCatch(multi_read(path, name), error = function(e) NULL)
    if (!is.null(result)) multi_set_data(result, notify = FALSE)
  }, ignoreInit = TRUE)

  if (isTRUE(example)) isolate({
    f <- beatox_example_file(EXAMPLE_SETTINGS$stats_file)
    out <- stats_prepare_data(stats_read_table(f, basename(f)))
    out$file_name <- basename(f)
    multi_set_data(out, notify = FALSE)
  })

  output$multi_import_status <- renderUI({
    imp <- multi_imported()
    if (is.null(imp)) return(p(class = "warning-text", "No data table imported yet."))
    d <- imp$data
    n_g <- table(d$Condition)
    div(
      class = "status-box",
      p(class = "success-text", "File '", imp$file_name, "' imported: ", nrow(d), " individuals."),
      tags$ul(
        tags$li(strong("Groups: "), paste0(names(n_g), " (", as.integer(n_g), ")", collapse = ", ")),
        tags$li(strong("Variables: "), paste(stats_biomarker_label(imp$variables), collapse = ", "))
      ),
      if (length(imp$warnings) > 0) div(p(class = "warning-text", "Warnings:"), tags$ul(lapply(imp$warnings, tags$li)))
    )
  })

  output$multi_replaced_table <- renderDT({
    imp <- multi_imported()
    req(imp)
    rep <- imp$replaced
    if (is.null(rep) || nrow(rep) == 0) {
      return(datatable(data.frame(Note = "No invalid values."), options = list(dom = "t"), rownames = FALSE))
    }
    datatable(format_table_sig4(group_column_names(rep)), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })

  output$multi_data_table <- renderDT({
    imp <- multi_imported()
    req(imp)
    df <- imp$data |> select(-Row_ID)
    df$Condition <- as.character(df$Condition)
    if (!imp$has_tank) df$Tank <- NULL
    datatable(format_table_sig4(group_column_names(df)), options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })


  ## Shared settings ---------------------------------------------------------

  multi_vars <- reactive({
    imp <- multi_imported()
    req(imp)
    v <- intersect(input$multi_variables, imp$variables)
    validate(need(length(v) >= 2, "Select at least two variables in the menu below the tabs."))
    v
  })

  # standardized data of the groups included (all the groups by default);
  # the z-scores and the imputation use the individuals of these groups
  multi_mat_for <- function(groups = NULL) {
    imp <- multi_imported()
    req(imp)
    d <- imp$data
    all_g <- levels(d$Condition)
    if (!is.null(groups)) {
      g <- intersect(groups, all_g)
      validate(need(length(g) >= 1, "Select at least one group in 'Groups included'."))
      if (length(g) < length(all_g)) {
        d <- d[as.character(d$Condition) %in% g, , drop = FALSE]
        d$Condition <- droplevels(d$Condition)
      }
    }
    out <- tryCatch(
      multi_matrix(d, multi_vars(), missing = if (is.null(input$multi_missing)) "median" else input$multi_missing,
                   scale = "zscore", log = isTRUE(input$multi_log)),
      error = function(e) e
    )
    validate(need(!inherits(out, "error"), if (inherits(out, "error")) conditionMessage(out) else ""))
    out
  }
  multi_mat <- reactive(multi_mat_for(NULL))
  multi_mat_pca <- reactive(multi_mat_for(input$multi_pca_group))
  multi_mat_heat <- reactive(multi_mat_for(input$multi_heat_group))

  # Distribution of the variables (justification of the log10 transformation)
  multi_skew <- reactive({
    imp <- multi_imported()
    req(imp)
    multi_skewness(imp$data, multi_vars())
  })
  output$multi_skewness_table <- renderDT(sortable_dt(multi_skew()))
  output$multi_log_advice <- renderUI({
    sk <- tryCatch(multi_skew(), error = function(e) NULL)
    if (is.null(sk)) return(NULL)
    n_rec <- sum(sk$`log10 recommended` == "Yes")
    n_pos <- sum(sk$`log10 recommended` != "Not possible (values <= 0)")
    if (n_pos < nrow(sk)) {
      return(span(class = "graph-options-note", "log10 not possible: some variables have values \u2264 0."))
    }
    if (n_rec >= nrow(sk) / 2) {
      span(class = "warning-text", style = "font-weight: 400;",
           "log10 recommended: ", n_rec, " of the ", nrow(sk), " variables are skewed (see the table below).")
    } else {
      span(class = "graph-options-note", "log10 not needed: ", n_rec, " of the ", nrow(sk), " variables are skewed.")
    }
  })

  data_used <- function(mat) renderUI({
    m <- tryCatch(mat(), error = function(e) NULL)
    if (is.null(m)) return(NULL)
    p(class = "data-used", strong("Data used: "), multi_data_text(m))
  })
  output$multi_data_used_pca <- data_used(multi_mat_pca)
  output$multi_data_used_heat <- data_used(multi_mat_heat)
  output$multi_data_used_perm <- data_used(multi_mat)

  style_of <- function(prefix, defaults = list()) {
    graph_style_server(input, output, session, prefix, multi_groups, defaults = defaults)
  }
  st_pca <- style_of("multi_pca_")
  st_pcavar <- style_of("multi_pcavar_", MULTI_DEFAULTS_PCA_CIRCLE)
  st_cor <- style_of("multi_cor_", MULTI_DEFAULTS_COR)
  st_heat <- style_of("multi_heat_", MULTI_DEFAULTS_HEAT)
  st_perm <- style_of("multi_perm_")
  st_ibr <- style_of("multi_ibr_", MULTI_DEFAULTS_IBR)

  # graph on screen and download menu of a drawing function
  plot_outputs <- function(id, draw, file_stem, width = 10, height = 8) {
    output[[id]] <- renderPlot(hover_capture(session, id, draw()))
    hover_tooltip_server(input, output, session, id)
    figure_download_server(input, output, paste0(id, "_dl"), draw = draw, file_stem = file_stem,
                           width = width, height = height)
  }

  # matrix figures (correlations, heatmap): the size of the figure on screen
  # and in the downloaded files follows the size of the cells
  # width available for a matrix figure (cm), from the width of its output
  # on screen (72 pixels per inch, as in renderPlot); NULL before display
  matrix_width_cm <- function(id) {
    w <- session$clientData[[paste0("output_", id, "_width")]]
    if (is.null(w) || !is.finite(w) || w < 200) return(NULL)
    (w - 10) / 72 * 2.54
  }

  matrix_outputs <- function(id, build, file_stem) {
    fig <- reactive(build_only(build()))
    # size in pixels (72 per inch, the resolution of renderPlot); messages
    # (no data, settings to change) shown in a box of the default size
    px <- function(k, default) {
      f <- tryCatch(fig(), error = function(e) NULL)
      if (is.null(f) || is.null(f$size)) default else round(f$size[k] * 72)
    }
    output[[id]] <- renderPlot(
      hover_capture(session, id, fig()),
      width = function() px(1, "auto"),
      height = function() px(2, 400)
    )
    figure_download_server(input, output, paste0(id, "_dl"), draw = function() print(fig()$plot),
                           file_stem = file_stem, width = function() fig()$size[1],
                           height = function() fig()$size[2])
  }

  sortable_dt <- function(df, page_length = 25) {
    if (is.null(df) || nrow(df) == 0) return(datatable(data.frame()))
    df <- group_column_names(df)
    for (col in names(df)) if (is.numeric(df[[col]])) df[[col]] <- signif(df[[col]], 4)
    datatable(df, options = list(pageLength = page_length, scrollX = TRUE, ordering = TRUE, order = list(),
                                 dom = if (nrow(df) > page_length) "tip" else "t"), rownames = FALSE)
  }

  matrix_df <- function(M, first = "Variable") {
    df <- as.data.frame(M, check.names = FALSE)
    cbind(stats::setNames(data.frame(rownames(M), stringsAsFactors = FALSE), first), df)
  }

  write_xlsx <- function(file, sheets) {
    wb <- openxlsx::createWorkbook()
    for (nm in names(sheets)) {
      df <- sheets[[nm]]
      if (is.null(df) || nrow(df) == 0) next
      df <- group_column_names(df)
      openxlsx::addWorksheet(wb, nm)
      openxlsx::writeData(wb, nm, round_numeric(df))
      openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(df)), widths = "auto")
    }
    if (length(names(wb)) == 0) {
      openxlsx::addWorksheet(wb, "Notes")
      openxlsx::writeData(wb, "Notes", data.frame(Note = "No result."))
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  }


  ## Tab 02 - PCA -------------------------------------------------------------

  multi_pca_res <- reactive(multi_pca(multi_mat_pca()))

  observeEvent(multi_pca_res(), {
    k <- length(multi_pca_res()$var_pct)
    ch <- setNames(seq_len(k), paste0("PC", seq_len(k)))
    x <- isolate(input$multi_pca_x)
    y <- isolate(input$multi_pca_y)
    updateSelectInput(session, "multi_pca_x", choices = ch, selected = if (!is.null(x) && as.numeric(x) <= k) x else 1)
    updateSelectInput(session, "multi_pca_y", choices = ch, selected = if (!is.null(y) && as.numeric(y) <= k) y else 2)
  })

  pca_axes <- reactive({
    k <- length(multi_pca_res()$var_pct)
    a <- suppressWarnings(as.integer(c(input$multi_pca_x, input$multi_pca_y)))
    if (length(a) < 2 || any(is.na(a)) || any(a > k)) a <- c(1L, 2L)
    a
  })

  output$multi_pca_info <- renderUI({
    m <- multi_mat_pca()
    p(em(
      nrow(m$Z), " individuals, ", length(m$variables), " variables",
      span(". ", .noWS = "before"),
      multi_missing_text(m),
      if (length(m$dropped) > 0) paste0(" Variables not used (fewer than 3 values, or constant): ",
                                        paste(m$dropped, collapse = ", "), ".")
    ))
  })

  pca_scores_draw <- function() {
    multi_plot_pca_scores(
      multi_pca_res(), axes = pca_axes(), ellipse = input$multi_pca_ellipse,
      centroids = !identical(input$multi_pca_centroids, FALSE), labels = isTRUE(input$multi_pca_labels),
      centroid_names = !identical(input$multi_pca_centroid_names, FALSE),
      style = st_pca$style(), title = input$multi_pca_title, x_label = input$multi_pca_x_label,
      y_label = input$multi_pca_y_label
    )
  }
  plot_outputs("multi_pca_scores", pca_scores_draw, "BEATOX_PCA_individuals", width = 8, height = 8)
  plot_outputs("multi_pca_circle", function() {
    multi_plot_pca_variables(multi_pca_res(), pca_axes(), st_pcavar$style(), title = input$multi_pcavar_title,
                             x_label = input$multi_pcavar_x_label, y_label = input$multi_pcavar_y_label,
                             colour_by = if (identical(input$multi_pcavar_colour_by, "cos2")) "cos2" else "none")
  }, "BEATOX_PCA_correlation_circle", width = 8, height = 8)
  plot_outputs("multi_pca_scree", function() multi_plot_scree(multi_pca_res(), st_pca$style()),
               "BEATOX_PCA_scree_plot", width = 10, height = 5)

  pca_tables <- reactive({
    pca <- multi_pca_res()
    list(
      `Eigenvalues` = pca$eigen,
      `Correlations with the PCs` = matrix_df(pca$cor),
      `Contributions (%)` = matrix_df(pca$contrib),
      `Coordinates of individuals` = cbind(Sample = pca$samples, Group = as.character(pca$groups),
                                           as.data.frame(pca$scores), stringsAsFactors = FALSE)
    )
  })
  output$multi_pca_eigen_table <- renderDT(sortable_dt(pca_tables()$Eigenvalues))
  output$multi_pca_cor_table <- renderDT(sortable_dt(pca_tables()$`Correlations with the PCs`))
  output$multi_pca_contrib_table <- renderDT(sortable_dt(pca_tables()$`Contributions (%)`))
  output$multi_pca_scores_table <- renderDT(sortable_dt(pca_tables()$`Coordinates of individuals`))
  output$multi_pca_download <- downloadHandler(
    filename = function() paste0("BEATOX_PCA_", Sys.Date(), ".xlsx"),
    content = function(file) write_xlsx(file, pca_tables())
  )


  ## Tab 03 - Correlations ------------------------------------------------------

  multi_cor_res <- reactive({
    imp <- multi_imported()
    req(imp)
    out <- tryCatch(
      multi_correlations(imp$data, multi_vars(), method = input$multi_cor_method,
                         p_adjust = if (is.null(input$multi_cor_adjust)) "holm" else input$multi_cor_adjust,
                         group = input$multi_cor_group),
      error = function(e) e
    )
    validate(need(!inherits(out, "error"), if (inherits(out, "error")) conditionMessage(out) else ""))
    out
  })
  cor_alpha <- reactive({
    a <- suppressWarnings(as.numeric(input$multi_cor_alpha))
    if (length(a) == 0 || is.na(a)) 0.05 else a
  })
  matrix_outputs("multi_cor_plot", function() {
    multi_plot_correlations(multi_cor_res(), st_cor$style(), show_values = isTRUE(input$multi_cor_values),
                            alpha = cor_alpha(), title = input$multi_cor_title,
                            insig = if (is.null(input$multi_cor_insig)) "stars" else input$multi_cor_insig,
                            layout = if (is.null(input$multi_cor_layout)) "full" else input$multi_cor_layout,
                            order = if (is.null(input$multi_cor_order)) "cluster" else input$multi_cor_order,
                            # half of the width of the window
                            width_cm = {
                              w <- matrix_width_cm("multi_cor_plot")
                              if (is.null(w)) NULL else w / 2
                            })
  }, "BEATOX_correlations")
  output$multi_cor_table <- renderDT({
    tb <- multi_cor_res()$table
    tb$Significance <- stats_stars(tb$`Adjusted p value`, cor_alpha())
    sortable_dt(tb)
  })
  output$multi_cor_download <- downloadHandler(
    filename = function() paste0("BEATOX_correlations_", Sys.Date(), ".xlsx"),
    content = function(file) {
      cr <- multi_cor_res()
      write_xlsx(file, list(
        `Pairs of variables` = cr$table,
        `Coefficients` = matrix_df(cr$r),
        `Adjusted p-values` = matrix_df(cr$p_adj),
        `Method` = data.frame(Item = c("Coefficient", "Correction", "Individuals"),
                              Value = c(cr$method, cr$p_adjust, cr$group))
      ))
    }
  )


  ## Tab 04 - Heatmap ---------------------------------------------------------

  multi_heat_matrix <- reactive(multi_heatmap_matrix(multi_mat_heat(), input$multi_heat_values))
  matrix_outputs("multi_heat_plot", function() {
    M <- multi_heat_matrix()
    multi_plot_heatmap(
      M, cluster_rows = !identical(input$multi_heat_cluster_rows, FALSE),
      cluster_cols = !identical(input$multi_heat_cluster_cols, FALSE),
      method = input$multi_heat_method, distance = input$multi_heat_distance,
      show_values = !identical(input$multi_heat_show_values, FALSE), style = st_heat$style(),
      title = input$multi_heat_title,
      # colored band of the groups (each row is an individual or a group)
      row_groups = if (identical(input$multi_heat_values, "individuals")) attr(M, "groups") else rownames(M),
      orientation = if (identical(input$multi_heat_orientation, "vertical")) "vertical" else "horizontal",
      width_cm = matrix_width_cm("multi_heat_plot")
    )
  }, "BEATOX_heatmap")
  output$multi_heat_table <- renderDT(sortable_dt(matrix_df(multi_heat_matrix(), "Row")))
  output$multi_heat_download <- downloadHandler(
    filename = function() paste0("BEATOX_heatmap_values_", Sys.Date(), ".xlsx"),
    content = function(file) write_xlsx(file, list(`z-scores` = matrix_df(multi_heat_matrix(), "Row")))
  )


  ## Tab 05 - PERMANOVA ---------------------------------------------------------

  output$multi_perm_done <- reactive(!is.null(multi_perm_result()))
  outputOptions(output, "multi_perm_done", suspendWhenHidden = FALSE)

  # new data or settings: the PERMANOVA must be run again
  observeEvent(list(multi_mat(), input$multi_perm_comparisons, input$multi_perm_reference, input$multi_perm_adjust,
                    input$multi_perm_alpha, input$multi_perm_n), {
    if (!is.null(multi_perm_result())) {
      multi_perm_result(NULL)
      multi_perm_message("The data or the settings changed: run the PERMANOVA again.")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$multi_perm_run, {
    m <- tryCatch(multi_mat(), error = function(e) NULL)
    if (is.null(m)) {
      multi_perm_message("Import a data table and select at least two variables first.")
      return()
    }
    res <- tryCatch(
      multi_permanova(
        m, permutations = as.integer(input$multi_perm_n), comparisons = input$multi_perm_comparisons,
        reference = input$multi_perm_reference, p_adjust = input$multi_perm_adjust,
        alpha = as.numeric(input$multi_perm_alpha)
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      multi_perm_result(NULL)
      multi_perm_message(conditionMessage(res))
      return()
    }
    multi_perm_result(res)
    multi_perm_message(NULL)
  })

  output$multi_perm_status <- renderUI({
    msg <- multi_perm_message()
    res <- multi_perm_result()
    tagList(
      if (!is.null(msg)) p(class = "warning-text", msg),
      if (!is.null(res)) {
        sig <- res$global$`p value` < res$alpha
        disp_sig <- res$permdisp$`p value` < res$alpha
        div(
          class = "formula-box",
          p(strong("PERMANOVA: "), "pseudo-F = ", stats_fmt(res$global$`Pseudo-F`), span(", R\u00b2 = ", .noWS = "before"),
            stats_fmt(res$global[["R\u00b2"]]), span(", ", .noWS = "before"), stats_p_text(res$global$`p value`), span(" (", .noWS = "after"), res$permutations, " permutations)."),
          p(class = if (sig) "success-text" else "",
            if (sig) "The groups differ significantly on the variables taken together." else
              "No significant multivariate difference between the groups."),
          if (sig && disp_sig) p(class = "warning-text", style = "font-weight: 400;",
            "The dispersions of the groups also differ (PERMDISP): the PERMANOVA result may come partly from ",
            "different dispersions, not only from different positions of the groups."),
          if (sig && !disp_sig) p("The dispersions of the groups are homogeneous (PERMDISP): the difference ",
                                  "comes from the positions (centroids) of the groups.")
        )
      }
    )
  })
  output$multi_perm_global <- renderDT({
    req(multi_perm_result())
    sortable_dt(multi_perm_result()$global)
  })
  output$multi_perm_disp <- renderDT({
    req(multi_perm_result())
    sortable_dt(multi_perm_result()$permdisp)
  })
  output$multi_perm_pairwise <- renderDT({
    req(multi_perm_result())
    sortable_dt(multi_perm_result()$pairwise)
  })
  plot_outputs("multi_perm_plot", function() {
    req(multi_perm_result())
    group_graph_draw(
      multi_permdisp_spec(multi_perm_result()), type = "box", show_points = TRUE, style = st_perm$style(),
      title = input$multi_perm_title, subtitle = input$multi_perm_subtitle,
      x_label = input$multi_perm_x_label, y_label = input$multi_perm_y_label
    )
  }, "BEATOX_PERMDISP")
  output$multi_perm_download <- downloadHandler(
    filename = function() paste0("BEATOX_PERMANOVA_", Sys.Date(), ".xlsx"),
    content = function(file) {
      res <- multi_perm_result()
      req(res)
      write_xlsx(file, list(
        `PERMANOVA` = res$global,
        `PERMDISP` = res$permdisp,
        `Pairwise comparisons` = res$pairwise,
        `Distances to centroids` = data.frame(Sample = res$samples, Group = as.character(res$groups),
                                              Distance = res$distances)
      ))
    }
  )


  ## Tab 06 - IBR-T / IBR --------------------------------------------------------

  output$multi_ibr_done <- reactive(!is.null(multi_ibr_result()))
  outputOptions(output, "multi_ibr_done", suspendWhenHidden = FALSE)
  output$multi_ibr_mode <- reactive(if (is.null(multi_ibr_result())) "" else multi_ibr_result()$mode)
  outputOptions(output, "multi_ibr_mode", suspendWhenHidden = FALSE)

  observeEvent(list(multi_imported(), input$multi_variables, input$multi_ibr_reference, input$multi_ibr_source,
                    input$multi_ibr_alpha, input$multi_ibr_inhibited), {
    if (!is.null(multi_ibr_result())) {
      multi_ibr_result(NULL)
      multi_ibr_message(list(type = "warning", text = "The data or the settings changed: calculate the index again."))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$multi_ibr_calculate, {
    imp <- multi_imported()
    if (is.null(imp)) {
      multi_ibr_message(list(type = "warning", text = "Import a data table first (tab 01. Data Import)."))
      return()
    }
    vars <- intersect(input$multi_variables, imp$variables)
    ref <- input$multi_ibr_reference
    if (identical(ref, "none")) ref <- NULL
    alpha <- suppressWarnings(as.numeric(input$multi_ibr_alpha))
    if (length(alpha) == 0 || is.na(alpha)) alpha <- 0.05
    n_g <- nlevels(imp$data$Condition)
    res <- tryCatch({
      if (is.null(ref) || !nzchar(ref)) {
        if (n_g < 2) stop("The IBR needs at least 2 groups.", call. = FALSE)
        out <- ibr_original(imp$data, vars, inhibited = intersect(input$multi_ibr_inhibited, vars))
        out$mode <- "ibr"
        out
      } else {
        if (n_g < IBRT_MIN_CONDITIONS) {
          stop("The IBR-T index needs at least ", IBRT_MIN_CONDITIONS, " groups (the reference and at least two other ",
               "groups); the data table has ", n_g, ".", call. = FALSE)
        }
        results <- if (identical(input$multi_ibr_source, "models")) {
          ibrt_results_models(imp$data, vars, ref, alpha, has_tank = imp$has_tank)
        } else {
          ibrt_results_univariate(imp$data, vars, ref, alpha)
        }
        out <- ibrt_calculate(results, ref, alpha)
        out$mode <- "ibrt"
        out$source <- input$multi_ibr_source
        out
      }
    }, error = function(e) e)
    if (inherits(res, "error")) {
      multi_ibr_result(NULL)
      multi_ibr_message(list(type = "error", text = conditionMessage(res)))
      return()
    }
    multi_ibr_result(res)
    multi_ibr_message(list(type = "success", text = if (res$mode == "ibr") {
      "Original IBR index calculated (no reference group): the groups are compared with each other."
    } else {
      paste0("IBR-T index calculated (reference: ", res$reference, "; variables integrated when the adjusted ",
             "p-value vs the reference is < ", res$alpha, ", ",
             if (identical(res$source, "models")) "statistical models" else "univariate tests", ").")
    }))
  })

  output$multi_ibr_status <- renderUI({
    m <- multi_ibr_message()
    res <- multi_ibr_result()
    tagList(
      if (!is.null(m)) p(class = if (m$type == "success") "success-text" else "warning-text", m$text),
      if (!is.null(res) && res$mode == "ibrt") lapply(res$warnings, function(w) p(class = "warning-text", style = "font-weight: 400;", w))
    )
  })

  output$multi_ibr_table <- renderDT({
    res <- multi_ibr_result()
    req(res)
    df <- group_column_names(if (res$mode == "ibr") res$ibr else res$ibrt)
    for (col in names(df)) if (is.numeric(df[[col]])) df[[col]] <- signif(df[[col]], 4)
    # columns as wide as their content (table not stretched to the window)
    datatable(df, rownames = FALSE, class = "display compact", width = "auto",
              options = list(dom = "t", ordering = FALSE, autoWidth = TRUE, scrollX = TRUE,
                             columnDefs = list(list(className = "dt-center", targets = "_all"))),
              style = "default") |>
      DT::formatStyle(columns = seq_along(df), `white-space` = "nowrap")
  })
  output$multi_ibr_values_table <- renderDT({
    res <- multi_ibr_result()
    req(res)
    sortable_dt(if (res$mode == "ibr") res$values else res$indices)
  })
  output$multi_ibr_excluded_ui <- renderUI({
    res <- multi_ibr_result()
    req(res)
    if (nrow(res$excluded) == 0) return(NULL)
    tagList(h3("Variables not used"), tableOutput("multi_ibr_excluded_table"))
  })
  output$multi_ibr_excluded_table <- renderTable({
    res <- multi_ibr_result()
    req(res)
    res$excluded
  })

  ibr_draw <- function() {
    res <- multi_ibr_result()
    req(res)
    if (res$mode == "ibr") {
      ibr_plot_original(res, style = st_ibr$style(), title = input$multi_ibr_title)
    } else {
      ibrt_plot_stars(res, all_variables = identical(input$multi_ibr_plot_variables, "all"),
                      style = st_ibr$style(), title = input$multi_ibr_title)
    }
  }
  plot_outputs("multi_ibr_plot", ibr_draw, "BEATOX_IBR_star_plot", width = 9, height = 9.5)

  output$multi_ibr_download <- downloadHandler(
    filename = function() paste0("BEATOX_", if (identical(multi_ibr_result()$mode, "ibr")) "IBR" else "IBR-T", "_", Sys.Date(), ".xlsx"),
    content = function(file) {
      res <- multi_ibr_result()
      req(res)
      if (res$mode == "ibr") {
        write_xlsx(file, list(
          IBR = res$ibr, `Values S` = res$values, `Variables not used` = res$excluded,
          Method = data.frame(Item = c("Method", "Reference group", "Software"),
                              Value = c("Original IBR (Beliaeff and Burgeot, 2002); mean area over the orders of the variables; IBR / n (Broeg and Lehtonen, 2006)",
                                        "None: standardization over the groups", APP_VERSION))
        ))
      } else {
        write_xlsx(file, list(
          `IBR-T` = res$ibrt, `Deviation indices` = res$indices, `Variables not used` = res$excluded,
          Method = data.frame(
            Item = c("Method", "Selection of the variables", "Reference group", "Significance threshold", "Software"),
            Value = c(
              "IBR-T (Catteau et al., 2023), refinement of IBRv2 (Sanchez et al., 2013)",
              paste0("Adjusted p-value of the comparison with the reference < alpha (",
                     if (identical(res$source, "models")) "statistical models, GLM / GLMM" else "univariate tests (same tests as the Univariate tests module)", ")"),
              res$reference, as.character(res$alpha), APP_VERSION
            )
          )
        ))
      }
    }
  )


  ## Settings for the R code module --------------------------------------------

  log_register(log, "multivariate", function() {
    imp <- multi_imported()
    if (is.null(imp)) return(NULL)
    list(
      file = imp$file_name,
      variables = intersect(input$multi_variables, imp$variables),
      positive_only = !identical(input$multi_positive_only, FALSE),
      missing = input$multi_missing,
      log = isTRUE(input$multi_log),
      reference = if (is.null(input$multi_ibr_reference) || input$multi_ibr_reference %in% c("", "none")) NULL else input$multi_ibr_reference,
      source = input$multi_ibr_source,
      alpha = suppressWarnings(as.numeric(input$multi_ibr_alpha)),
      permutations = as.integer(input$multi_perm_n),
      inhibited = if (is.null(input$multi_ibr_reference) || input$multi_ibr_reference %in% c("", "none")) {
        intersect(input$multi_ibr_inhibited, imp$variables)
      }
    )
  })

  invisible(multi_imported)
}
