# UI - Multivariate analyses tab content ====================================

# Tabs that use the standardized data (z-scores).
MULTI_TABS_STANDARDIZED <- c("02. PCA", "04. Heatmap", "05. PERMANOVA")

# Settings of the graph editor for each graph of the module.
MULTI_ITEMS_PCA <- c(
  "size_title", "size_axis_title", "size_axis_text", "size_annot", "bold_title",
  "col_title", "col_axis_title", "col_axis_text", "col_annot", "font",
  "palette", "theme", "bg", "col_grid", "col_axis", "axis_lwd", "x_title_gap", "y_title_gap",
  "point_shape", "size_points", "point_alpha", "size_mean",
  "legend_pos", "legend_title", "size_legend", "size_legend_title", "col_legend_title"
)
MULTI_ITEMS_PCA_CIRCLE <- c(
  "size_title", "size_axis_title", "size_axis_text", "size_annot", "bold_title",
  "col_title", "col_axis_title", "col_axis_text", "col_annot", "font",
  "col_arrows", "arrow_lwd", "col_circle",
  "theme", "bg", "col_grid", "col_axis", "axis_lwd", "x_title_gap", "y_title_gap",
  "legend_pos", "size_legend", "size_legend_title", "col_legend_title"
)
MULTI_DEFAULTS_PCA_CIRCLE <- list(legend_pos = "right")
# matrices (correlations, heatmap): cells and dendrograms
MULTI_ITEMS_CELLS <- c("cell_width", "cell_height", "size_values", "col_values", "cell_digits",
                       "col_cell_border", "cell_border_lwd")
MULTI_ITEMS_DENDRO <- c("dendro_row_size", "dendro_col_size", "dendro_lwd", "col_dendro")
MULTI_ITEMS_COR <- c("size_title", "size_axis_text", "bold_title", "col_title", "col_axis_text", "font", "x_angle",
                     MULTI_ITEMS_CELLS, "size_stars", MULTI_ITEMS_DENDRO,
                     "legend_pos", "key_title", "size_legend", "size_legend_title", "col_legend_title")
MULTI_ITEMS_HEAT <- c("size_title", "size_axis_text", "bold_title", "col_title", "col_axis_text", "font", "x_angle",
                      MULTI_ITEMS_CELLS, MULTI_ITEMS_DENDRO, "group_band", "palette",
                      "legend_pos", "key_title", "size_legend", "size_legend_title", "col_legend_title",
                      "group_legend_pos", "group_legend_title")
# default values specific to these graphs
MULTI_DEFAULTS_COR <- list(x_angle = 90, legend_pos = "right", cell_digits = 2, key_title = "r",
                           size_axis_text = MULTI_COR_TEXT[["names"]], size_values = MULTI_COR_TEXT[["values"]],
                           size_stars = MULTI_COR_TEXT[["stars"]])
MULTI_DEFAULTS_HEAT <- list(x_angle = 0, legend_pos = "right", cell_digits = 1, size_values = 2,
                            group_band = FALSE, group_legend_pos = "none")
MULTI_MATRIX_LEGEND <- c("Right" = "right", "Left" = "left", "Top" = "top", "Bottom" = "bottom", "No legend" = "none")
MULTI_MATRIX_ANGLES <- c("Vertical (90\u00b0)" = "90", "Oblique (45\u00b0)" = "45", "Horizontal" = "0")
MULTI_ITEMS_PERM <- setdiff(GRAPH_ITEMS_GROUPS, c("size_annot", "col_annot"))
MULTI_ITEMS_IBR <- c("size_title", "size_axis_title", "size_axis_text", "bold_title",
                     "col_title", "col_axis_title", "col_axis_text", "font",
                     "palette", "col_grid", "point_shape", "size_points", "line_lwd",
                     "legend_pos", "size_legend", "size_legend_title", "col_legend_title")
MULTI_DEFAULTS_IBR <- list(size_axis_title = PLOT_TEXT[["names"]], legend_pos = "bottom")
MULTI_IBR_LEGEND <- c("Bottom" = "bottom", "Right" = "right", "Left" = "left", "No legend" = "none")

# Settings of an analysis (statistical choices), above the graph editor.
multi_settings_box <- function(...) {
  div(class = "formula-box settings-compact", div(class = "graph-style-section", "Settings of the analysis"), ...)
}

# Groups included in an analysis (all by default).
multi_group_input <- function(id) {
  selectizeInput(id, "Groups included", choices = character(0), multiple = TRUE,
                 options = list(plugins = list("remove_button")))
}

# Section of a table (the tables are hidden by default, see
# section_toggle_js).
hidden_section <- function(title, ...) {
  tagList(h3(title), ...)
}

multi_plot_downloads <- function(id_stem) {
  figure_download_ui(sub("_dl$", "", id_stem) |> paste0("_dl"))
}

# Output of a matrix figure (correlations, heatmap): its size is set by the
# server from the size of the cells; scroll bar when wider than the window.
matrix_plot_output <- function(id) {
  div(style = "overflow-x: auto; overflow-y: hidden;", plotOutput(id, height = "auto"))
}

multi_tab_ui <- function(example = FALSE) tabPanel(
  "Multivariate analyses",

  br(),

  h1("Multivariate analyses"),

  p(
    "Integration of several variables measured on the same individuals: exploration ",
    "(principal component analysis), correlations between the variables, heatmap with ",
    "clustering, multivariate test of the differences between groups (PERMANOVA, permutational ",
    "multivariate analysis of variance) and integrated biomarker response indices (IBR-T, ",
    "Integrative Biomarker Response \u2013 Threshold; IBR, Integrated Biomarker Response)."
  ),

  div(class = "settings-below-tabs", conditionalPanel(
    condition = "output.multi_has_data && input.multi_tabs != '01. Data Import'",
    div(
      class = "formula-box settings-compact",
      fluidRow(
        column(6, selectizeInput(
          "multi_variables", "Variables analyzed", choices = character(0), multiple = TRUE,
          options = list(plugins = list("remove_button"))
        ))
      ),
      # data preparation: only for the analyses on the standardized data
      conditionalPanel(
        condition = paste0("['", paste(MULTI_TABS_STANDARDIZED, collapse = "', '"), "'].indexOf(input.multi_tabs) >= 0"),
        div(class = "graph-style-section", "Preparation of the data (PCA, heatmap, PERMANOVA)"),
        fluidRow(
          column(4, selectInput("multi_missing", "Missing values", choices = MULTI_MISSING, selected = "median")),
          column(3, div(style = "margin-top: 28px;", checkboxInput("multi_log", "log10 transformation", value = FALSE))),
          column(5, div(style = "margin-top: 30px;", uiOutput("multi_log_advice")))
        ),
        p(class = "graph-options-note",
          "The variables are then standardized (z-scores), as required for variables measured in different units."),
        tags$details(
          class = "check-details",
          tags$summary("Why these settings? Distribution of each variable (skewness)"),
          div(
            class = "check-details-body",
            tags$ul(
              tags$li(strong("z-scores (always applied here): "), "z = (x \u2212 mean of the variable) / standard ",
                      "deviation of the variable. Each variable gets a mean of 0 and a standard deviation of 1: ",
                      "variables measured in different units have the same weight. Without it, the PCA, the heatmap and the ",
                      "distances of the PERMANOVA would reflect the scales of the units, not the biology."),
              tags$li(strong("log10 transformation (optional): "), "justified for right-skewed variables (a few very high ",
                      "values), frequent for enzyme activities and oxidative damage. Recommended when the skewness of ",
                      "most variables is above 1 and decreases after log10 (table below)."),
              tags$li(strong("Missing values: "), "these analyses need a value for every variable of every individual. ",
                      "The missing values are replaced by the median of the variable (robust to extreme values) or ",
                      "by its mean. Removing the individuals with missing values avoids any imputation, but all their other data are lost. Prefer ",
                      "removal when there are many missing values."),
              tags$li(strong("Correlations and IBR-T / IBR: "), "computed on the raw values (correlations do not ",
                      "depend on the scale; the indices include their own standardization).")
            ),
            DTOutput("multi_skewness_table")
          )
        )
      )
    )
  )),

  bs4Dash::tabsetPanel(

    id = "multi_tabs",
    selected = "01. Data Import",

    ## Tab 01 - Data import ---------------------------------------------------

    tabPanel(
      "01. Data Import",
      br(),
      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "Table format"),
        tags$ul(
          tags$li(strong("Column "), code("Sample"), span(": individual identifier (one row per individual).", .noWS = "before")),
          tags$li(strong("Column "), code("Group"), " (or ", code("Groupe"), span(", ", .noWS = "before"), code("Condition"), " or ", code("Site"), span(", used in this order of priority): experimental condition, or sampling site / station.", .noWS = "before")),
          tags$li(strong("Column "), code("Tank"), " (optional): used by the statistical models of the IBR-T index only."),
          tags$li(strong("Following columns: "), "one column per numeric variable (at least two)."),
          tags$li(strong("File formats: "), code(".csv"), " / ", code(".txt"), " or ", code(".xlsx"), " / ", code(".xls"), " (first sheet).")
        )
      ),
      checkboxInput(
        "multi_positive_only",
        "Variables that can only be positive: replace negative or zero values by NA",
        value = TRUE
      ),
      if (example) example_files_note(EXAMPLE_SETTINGS$stats_file),
      div(class = "input-third", fileInput("multi_data_file", "Upload the data table", accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"))),
      uiOutput("multi_import_status"),
      hr(),
      h2("Invalid values replaced by NA"),
      DTOutput("multi_replaced_table"),
      hr(),
      h2("Imported data"),
      DTOutput("multi_data_table")
    ),

    ## Tab 02 - PCA ------------------------------------------------------------

    tabPanel(
      "02. PCA",
      br(),
      p(
        "Principal component analysis: the ",
        "variables are summarized by a few uncorrelated components. The graph of the individuals shows ",
        "how the groups separate; the correlation circle shows which variables drive the components ",
        "(arrows close to the circle: variables well represented). The PCA is exploratory: test the ",
        "differences between groups in tab 05. PERMANOVA."
      ),
      uiOutput("multi_data_used_pca"),
      uiOutput("multi_pca_info"),
      multi_settings_box(fluidRow(
        column(4, multi_group_input("multi_pca_group")),
        column(2, selectInput("multi_pca_x", "X axis", choices = c("PC1" = 1), selected = 1)),
        column(2, selectInput("multi_pca_y", "Y axis", choices = c("PC2" = 2), selected = 2))
      )),
      h3("Graphs"),
      graph_style_ui("multi_pca_", text_inputs = c("title", "x_label", "y_label"), items = MULTI_ITEMS_PCA,
                     title = "Edit the graph of the individuals",
                     labels = list(size_annot = "Names of the centroids", col_annot = "Names of the centroids",
                                   size_mean = "Size of the centroids"),
                     options = graph_fold(
                       "Ellipses, centroids and names", open = TRUE,
                       fluidRow(
                         column(4, selectInput("multi_pca_ellipse", "Ellipses of the groups", choices = MULTI_ELLIPSES, selected = "data")),
                         column(4,
                                checkboxInput("multi_pca_centroids", "Show the group centroids", TRUE),
                                checkboxInput("multi_pca_centroid_names", "Show the names of the groups above the centroids", TRUE),
                                checkboxInput("multi_pca_labels", "Show the names of the individuals", FALSE))
                       ),
                       p(class = "graph-options-note",
                         "Ellipses: by default, each ellipse is expected to contain 95% of the individuals of its group ",
                         "(spread of the group, as in MetaboAnalyst). The 95% confidence ellipse of the centroid (mean of ",
                         "the group, Hotelling T\u00b2 region) is smaller and shrinks as the number of individuals increases. ",
                         "It describes the precision of the centroid; the PERMANOVA (tab 05) tests the differences ",
                         "between groups.")
                     )),
      graph_style_ui("multi_pcavar_", text_inputs = c("title", "x_label", "y_label"), items = MULTI_ITEMS_PCA_CIRCLE,
                     title = "Edit the correlation circle", defaults = MULTI_DEFAULTS_PCA_CIRCLE,
                     labels = list(size_annot = "Names of the variables", col_annot = "Names of the variables",
                                   col_arrows = "Color of the arrows (single color)",
                                   legend_pos = "Position of the cos2 color key"),
                     options = graph_fold(
                       "Color of the arrows", open = TRUE,
                       radioButtons("multi_pcavar_colour_by", NULL, inline = TRUE,
                                    choices = c("Single color" = "none",
                                                "Quality of representation (cos2)" = "cos2"),
                                    selected = "none"),
                       p(class = "graph-options-note",
                         "cos2 = sum of the squared correlations of the variable with the X and Y components. A value ",
                         "close to 1 means that the variable is well represented on this plane (arrow close to the circle).")
                     )),
      fluidRow(
        column(6, hover_plot_output("multi_pca_scores", height = "560px"), multi_plot_downloads("multi_pca_scores_dl")),
        column(6, hover_plot_output("multi_pca_circle", height = "560px"), multi_plot_downloads("multi_pca_circle_dl"))
      ),
      hr(),
      h3("Variance explained"),
      plotOutput("multi_pca_scree", height = "380px"),
      figure_download_ui("multi_pca_scree_dl"),
      hidden_section("Eigenvalues", DTOutput("multi_pca_eigen_table")),
      hidden_section(
        "Correlations of the variables with the components",
        p(class = "graph-options-note",
          "Coordinates of the arrows of the correlation circle: the higher the absolute value, the more the ",
          "variable drives the component (sign: direction). Used to interpret the components."),
        DTOutput("multi_pca_cor_table")
      ),
      hidden_section(
        "Contributions of the variables to the components (%)",
        p(class = "graph-options-note", "Share of each variable in the construction of each component (sum = 100%)."),
        DTOutput("multi_pca_contrib_table")
      ),
      hidden_section("Coordinates of the individuals", DTOutput("multi_pca_scores_table")),
      br(),
      download_location_note(),
      downloadButton("multi_pca_download", "Download the PCA results (Excel)")
    ),

    ## Tab 03 - Correlations -------------------------------------------------

    tabPanel(
      "03. Correlations",
      br(),
      p(
        "Pairwise correlations between the variables (all the individuals with values for both ",
        "variables). Spearman correlations (on the ranks) are robust to outliers and detect non-linear ",
        "monotonic relations; Pearson correlations measure linear relations. The p-values are ",
        "corrected for the number of pairs of variables. A correlation does not mean a causal link. ",
        "By default, as in MetaboAnalyst, the variables are ordered by hierarchical clustering (distance 1 \u2212 r, ",
        "average linkage): the variables that are correlated with each other are side by side, joined by the ",
        "dendrogram."
      ),
      p(class = "data-used", strong("Data used: "), "raw values (all the individuals with a value for both variables)."),
      multi_settings_box(
        fluidRow(
          column(3, multi_group_input("multi_cor_group")),
          column(3, radioButtons("multi_cor_method", "Coefficient", choices = c("Spearman" = "spearman", "Pearson" = "pearson"),
                                 selected = "spearman")),
          column(3, selectInput("multi_cor_adjust", "Correction of the p-values",
                                choices = c(UNI_P_ADJUST, "None" = "none"), selected = "holm")),
          column(3, selectInput("multi_cor_alpha", "Significance threshold (\u03b1)", choices = UNI_ALPHA_CHOICES, selected = "0.05"))
        ),
        p(class = "graph-options-note",
          "Significance from the adjusted p-values: * < \u03b1, ** < 0.01, *** < 0.001. With many variables, the ",
          "Holm correction is strict: the Benjamini-Hochberg correction (false discovery rate) is less conservative ",
          "and commonly used for exploratory correlation matrices.")
      ),
      h3("Correlation matrix"),
      graph_style_ui("multi_cor_", text_inputs = "title", items = MULTI_ITEMS_COR, defaults = MULTI_DEFAULTS_COR,
                     labels = list(size_axis_text = "Variable names", col_axis_text = "Variable names",
                                   x_angle = "Angle of the names below the matrix",
                                   size_values = "Text size of the coefficients",
                                   col_values = "Text color in the cells (coefficients, stars, crosses)",
                                   cell_digits = "Decimals of the coefficients",
                                   dendro_row_size = "Width of the left dendrogram (cm; 0 = hidden)",
                                   dendro_col_size = "Height of the top dendrogram (cm; 0 = hidden)",
                                   size_legend = "Text size of the color key", size_legend_title = "Title size of the color key",
                                   col_legend_title = "Title color of the color key"),
                     choices = list(legend_pos = MULTI_MATRIX_LEGEND, x_angle = MULTI_MATRIX_ANGLES),
                     extra = list(
                       "Cells of the matrix" = fluidRow(
                         column(4, selectInput("multi_cor_layout", "Matrix", choices = c("Full matrix" = "full", "Lower triangle" = "lower"),
                                               selected = "full")),
                         column(4, selectInput("multi_cor_insig", "Significance on the matrix",
                                               choices = c("Stars on the significant correlations" = "stars",
                                                           "Non-significant correlations crossed out" = "cross",
                                                           "Non-significant correlations left blank" = "blank",
                                                           "Not shown" = "none"), selected = "stars")),
                         column(4, div(style = "margin-top: 28px;", checkboxInput("multi_cor_values", "Show the values (coefficients)", FALSE)))
                       ),
                       "Dendrograms" = fluidRow(
                         column(6, selectInput("multi_cor_order", "Order of the variables",
                                               choices = c("Hierarchical clustering (with dendrograms)" = "cluster",
                                                           "Order of the data table (no dendrogram)" = "table"),
                                               selected = "cluster"))
                       )
                     )),
      p(class = "graph-options-note",
        "Automatic cell size: the matrix fills half of the width of the window. With a cell size set in the menu above, ",
        "the figure can be wider than the window (scroll horizontally); the downloaded file has the same size."),
      matrix_plot_output("multi_cor_plot"),
      multi_plot_downloads("multi_cor_plot_dl"),
      hr(),
      h3("Correlations of each pair of variables"),
      DTOutput("multi_cor_table"),
      br(),
      downloadButton("multi_cor_download", "Download the correlations (Excel)")
    ),

    ## Tab 04 - Heatmap ------------------------------------------------------

    tabPanel(
      "04. Heatmap",
      br(),
      p(
        "Standardized values (z-scores: 0 = mean of the individuals included, \u00b11 = one standard deviation) ",
        "of each variable, for each group (mean of the group) or each individual. The dendrograms group ",
        "the rows and the columns that have similar profiles (hierarchical clustering)."
      ),
      uiOutput("multi_data_used_heat"),
      multi_settings_box(fluidRow(
        column(3, multi_group_input("multi_heat_group")),
        column(3, radioButtons("multi_heat_values", "Rows", choices = c("Groups (means)" = "means", "Individuals" = "individuals"),
                               selected = "means")),
        column(3, selectInput("multi_heat_method", "Clustering method", choices = MULTI_CLUSTER_METHODS, selected = "ward.D2")),
        column(3, selectInput("multi_heat_distance", "Distance", choices = c("Euclidean" = "euclidean", "1 - correlation" = "correlation"),
                              selected = "euclidean"))
      )),
      h3("Heatmap"),
      graph_style_ui("multi_heat_", text_inputs = "title", items = MULTI_ITEMS_HEAT, defaults = MULTI_DEFAULTS_HEAT,
                     colour_note = "Colors of the band that shows the group of each row (or column).",
                     labels = list(size_axis_text = "Row and column names", col_axis_text = "Row and column names",
                                   x_angle = "Angle of the column names",
                                   legend_pos = "Position of the color key (z-score)",
                                   key_title = "Title of the color key",
                                   dendro_row_size = "Width of the row dendrogram (cm; 0 = hidden)",
                                   dendro_col_size = "Height of the column dendrogram (cm; 0 = hidden)",
                                   size_legend = "Legend text size"),
                     choices = list(legend_pos = MULTI_MATRIX_LEGEND, group_legend_pos = MULTI_MATRIX_LEGEND,
                                    x_angle = MULTI_MATRIX_ANGLES),
                     options = graph_fold(
                       "Orientation", open = TRUE,
                       radioButtons("multi_heat_orientation", NULL, inline = TRUE,
                                    choices = c("Horizontal (variables in columns)" = "horizontal",
                                                "Vertical (variables in rows)" = "vertical"),
                                    selected = "horizontal")
                     ),
                     extra = list(
                       "Cells of the matrix" = checkboxInput("multi_heat_show_values", "Show the values (z-scores)", TRUE),
                       "Dendrograms" = tagList(
                         checkboxInput("multi_heat_cluster_rows", "Dendrogram of the groups / individuals (clustering)", TRUE),
                         checkboxInput("multi_heat_cluster_cols", "Dendrogram of the variables (clustering)", TRUE)
                       )
                     )),
      p(class = "graph-options-note",
        "Automatic cell size: the heatmap fills the width of the window. With a cell size set in the menu above, ",
        "the figure can be wider than the window (scroll horizontally); the downloaded file has the same size."),
      matrix_plot_output("multi_heat_plot"),
      multi_plot_downloads("multi_heat_plot_dl"),
      hr(),
      h3("Values of the heatmap (z-scores)"),
      DTOutput("multi_heat_table"),
      br(),
      downloadButton("multi_heat_download", "Download the values (Excel)")
    ),

    ## Tab 05 - PERMANOVA --------------------------------------------------------

    tabPanel(
      "05. PERMANOVA",
      br(),
      p(
        "Multivariate test of the differences between groups on all the variables together ",
        span("(", .noWS = "after"), ref_link("Anderson, 2001", "anderson2001"), span("): Euclidean distances between the ", .noWS = "before"),
        "individuals (on the standardized variables), pseudo-F statistic, p-value from permutations ",
        "of the individuals among the groups. A significant PERMANOVA can come from different positions (centroids) or ",
        span("from different dispersions of the groups: the PERMDISP test (", .noWS = "after"),
        ref_link("Anderson, 2006", "anderson2006"), span(") checks the homogeneity of the dispersions.", .noWS = "before")
      ),
      uiOutput("multi_data_used_perm"),
      p(class = "warning-text", style = "font-weight: 400;",
        "Here, each individual is treated as an experimental unit. With several individuals per tank, the true experimental unit ",
        "is the tank: interpret the results with caution (pseudoreplication)."),
      multi_settings_box(
        fluidRow(
          column(3, selectInput("multi_perm_n", "Permutations", choices = MULTI_PERMUTATIONS, selected = 9999)),
          column(3, radioButtons("multi_perm_comparisons", "Pairwise comparisons",
                                 choices = c("All pairs" = "all", "Each group vs reference" = "reference"), selected = "all")),
          column(2, conditionalPanel("input.multi_perm_comparisons == 'reference'",
                                     selectInput("multi_perm_reference", "Reference group", choices = character(0)))),
          column(2, selectInput("multi_perm_adjust", "Correction", choices = UNI_P_ADJUST, selected = "holm")),
          column(2, selectInput("multi_perm_alpha", "Significance threshold (\u03b1)", choices = UNI_ALPHA_CHOICES, selected = "0.05"))
        )
      ),
      actionButton("multi_perm_run", "Run the PERMANOVA", icon = icon("play"), class = "btn-primary"),
      br(), br(),
      uiOutput("multi_perm_status"),
      conditionalPanel(
        "output.multi_perm_done",
        h3("Global test"),
        DTOutput("multi_perm_global"),
        h3("Homogeneity of the multivariate dispersions (PERMDISP)"),
        DTOutput("multi_perm_disp"),
        h3("Pairwise comparisons"),
        DTOutput("multi_perm_pairwise"),
        hr(),
        h3("Graph: distances of the individuals to the centroid of their group"),
        p(class = "graph-options-note",
          "Graph of the PERMDISP test: for each group, distances of the individuals to the center of the group ",
          "in the space of all the variables. Groups with larger distances are more heterogeneous. When the ",
          "dispersions differ, a significant PERMANOVA may reflect a difference in heterogeneity rather than (or ",
          "as well as) a difference in position of the groups."),
        graph_style_ui("multi_perm_", text_inputs = c("title", "subtitle", "x_label", "y_label"), items = MULTI_ITEMS_PERM),
        hover_plot_output("multi_perm_plot", height = "560px"),
        multi_plot_downloads("multi_perm_plot_dl"),
        br(),
        downloadButton("multi_perm_download", "Download the PERMANOVA results (Excel)")
      )
    ),

    ## Tab 06 - IBR-T index ----------------------------------------------------

    tabPanel("06. IBR-T index", br(), multi_ibr_ui())
  )
)


multi_ibr_ui <- function() tagList(
  p(
    "Integration of the variables into one index per group. ",
    strong("With a reference group"), span(" (e.g., the control): IBR-T index (", .noWS = "after"),
    ref_link("Catteau et al., 2023", "catteau"), span("), a refinement of the IBRv2 index (", .noWS = c("before", "after")),
    ref_link("Sanchez et al., 2013", "sanchez"), span("), integrating the variables that differ ", .noWS = "before"),
    "significantly from the reference. ", strong("Without a reference group"), span(": original IBR index (", .noWS = c("before", "after")),
    ref_link("Beliaeff and Burgeot, 2002", "beliaeff"), span("); each variable is standardized across the ", .noWS = "before"),
    "groups, so the groups are compared with each other, not with a control."
  ),
  p(class = "data-used", strong("Data used: "), "raw values (means of the groups); the index includes its own ",
    "standardization, so the variables are not transformed beforehand."),

  multi_settings_box(
    fluidRow(
      column(4, selectInput("multi_ibr_reference", "Reference group", choices = c("None (original IBR)" = "none"))),
      column(5, conditionalPanel(
        "input.multi_ibr_reference != 'none'",
        radioButtons("multi_ibr_source", "Significance of the differences with the reference",
                     choices = c("Univariate tests (same tests as the Univariate tests module)" = "univariate",
                                 "Statistical models (GLM / GLMM, default distribution)" = "models"),
                     selected = "univariate")
      )),
      column(3, conditionalPanel(
        "input.multi_ibr_reference != 'none'",
        selectInput("multi_ibr_alpha", "Significance threshold (\u03b1)", choices = UNI_ALPHA_CHOICES, selected = "0.05")
      )),
      column(8, conditionalPanel(
        "input.multi_ibr_reference == 'none'",
        selectizeInput("multi_ibr_inhibited", "Variables whose biological effect is an inhibition (e.g., AChE)",
                       choices = character(0), multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"))),
        p(class = "graph-options-note",
          "Their standardized values are reversed (Z = \u2212Y), so that a stronger inhibition gives a higher ",
          "score, as in Beliaeff and Burgeot (2002). Leave empty when every variable is expected to increase ",
          "under stress.")
      ))
    )
  ),
  actionButton("multi_ibr_calculate", "Calculate the index", icon = icon("play"), class = "btn-primary"),
  br(), br(),

  tags$details(
    class = "check-details",
    tags$summary("Method of the IBR-T index (with a reference group)"),
    div(
      class = "check-details-body",
      calc_step(1, "Mean of each variable in each group", "X\u0305<sub>j,k</sub>",
                "Arithmetic mean (univariate tests) or mean estimated by the model (statistical models)."),
      calc_step(2, "Induction / inhibition index", "Y<sub>j,k</sub> = log<sub>10</sub>(X\u0305<sub>j,k</sub> / X\u0305<sub>j,0</sub>)",
                "X\u0305", tags$sub("j,0"), " = mean of the reference group. The means must be positive."),
      calc_step(3, "Standard deviation of Y", "sd(Y<sub>j</sub>) over all the groups, reference included (Y<sub>j,0</sub> = 0)",
                "m + 1 values (m exposed groups and the reference), divided by m (worked example of Catteau et al., 2023, Fig. 2)."),
      calc_step(4, "Deviation index", "A<sub>j,k</sub> = Y<sub>j,k</sub> / sd(Y<sub>j</sub>)", "A > 0: induction; A < 0: inhibition."),
      calc_step(5, "IBR-T of each group", "IBR-T<sub>k</sub> = (1/J) \u03a3<sub>j</sub> |A<sub>j,k</sub>|",
                "Mean over the J variables that differ significantly from the reference for group k ",
                "(adjusted p-value < \u03b1); IBR-T = 0 when none does."),
      p(
        strong("Selection of the variables: "), "in Catteau et al. (2023), a variable enters the IBR-T ",
        "when its response exceeds threshold values (bounds of the reference range of the biomarker, ",
        "established beforehand). Without such values, BEATOX uses the reference group of the study and ",
        "retains a variable when it differs significantly from that group (statistical test). Report this ",
        "choice in the methods of a publication."
      ),
      p(class = "warning-text", style = "font-weight: 400;",
        "The index is relative to the groups of the study, and the selection of the variables depends ",
        "on the statistical power (number of individuals or tanks): compare IBR-T values only between ",
        "groups of the same study.")
    )
  ),
  tags$details(
    class = "check-details",
    tags$summary("Method of the original IBR index (without a reference group)"),
    div(
      class = "check-details-body",
      calc_step(1, "Mean of each variable in each group", "X\u0305<sub>j,k</sub>", ""),
      calc_step(2, "Standardization over the groups", "Y<sub>j,k</sub> = (X\u0305<sub>j,k</sub> \u2212 m<sub>j</sub>) / s<sub>j</sub>",
                "m<sub>j</sub> and s<sub>j</sub>: mean and standard deviation of the group means of variable j."),
      calc_step(3, "Direction of the effect", "Z<sub>j,k</sub> = \u2212Y<sub>j,k</sub> (inhibition) or Y<sub>j,k</sub> (activation)",
                "Variables whose biological effect is an inhibition: chosen in the settings above."),
      calc_step(4, "Score", "S<sub>j,k</sub> = Z<sub>j,k</sub> + |min<sub>k</sub>(Z<sub>j,k</sub>)|", "S \u2265 0: 0 for the group with the lowest value."),
      calc_step(5, "IBR of each group", "IBR<sub>k</sub> = \u00bd sin(2\u03c0/n) \u03a3<sub>j</sub> S<sub>j,k</sub> S<sub>j+1,k</sub>",
                "Area of the star plot of the n variables (the last one joined to the first)."),
      p(
        "The area depends on the order of the variables: the mean area over all the orders is also ",
        span("given, as well as IBR / n to compare indices calculated with different numbers of variables (", .noWS = "after"),
        ref_link("Broeg and Lehtonen, 2006", "broeg"), span("). All the variables are integrated (no test): ", .noWS = "before"),
        "a high IBR means that, compared with the other groups, the group responds strongly in the ",
        "expected direction of each variable (an increase, or a decrease for the variables marked as ",
        "inhibited)."
      )
    )
  ),

  br(),
  uiOutput("multi_ibr_status"),
  conditionalPanel(
    "output.multi_ibr_done",
    h3("Index of each group"),
    div(class = "table-open table-narrow", DTOutput("multi_ibr_table", width = "auto")),
    br(),
    h3("Star plot"),
    graph_style_ui("multi_ibr_", text_inputs = "title", items = MULTI_ITEMS_IBR, defaults = MULTI_DEFAULTS_IBR,
                   labels = list(size_axis_title = "Variable names", col_axis_title = "Variable names",
                                 size_axis_text = "Axis labels (scale)", col_axis_text = "Axis labels (scale)",
                                 col_grid = "Grid of the radar", line_lwd = "Width of the lines"),
                   choices = list(legend_pos = MULTI_IBR_LEGEND),
                   options = conditionalPanel(
                     "output.multi_ibr_mode == 'ibrt'",
                     graph_fold(
                       "Variables shown", open = TRUE,
                       radioButtons(
                         "multi_ibr_plot_variables", NULL,
                         choices = c("Variables selected for the IBR-T (illustrates the IBR-T index)" = "selected",
                                     "All variables, significant or not (profile of the variables, not the IBR-T)" = "all"),
                         selected = "selected", width = "100%"
                       )
                     )
                   )),
    hover_plot_output("multi_ibr_plot", height = "880px"),
    multi_plot_downloads("multi_ibr_plot_dl"),
    br(),
    h3("Values of each variable"),
    DTOutput("multi_ibr_values_table"),
    uiOutput("multi_ibr_excluded_ui"),
    br(),
    downloadButton("multi_ibr_download", "Download the index results (Excel)")
  )
)
