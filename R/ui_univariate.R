# UI - Univariate tests tab content =======================================

# Introduction common to the strategy tabs of the statistical modules.
STATS_STRATEGY_TITLE <- "How does this module analyze your data?"
stats_strategy_intro <- function() {
  p(
    "You measured one or several variables in samples from different groups. ",
    "The scientific question is simple: is there a difference between the groups for each variable? ",
    "This page explains, step by step, the statistical strategy adopted to answer this question. ",
    "The same strategy is applied to every variable and every study, so that results can be compared."
  )
}

uni_strategy_ui <- function() tagList(

  h2(STATS_STRATEGY_TITLE),

  stats_strategy_intro(),

  stats_section(
    "1. Checking the assumptions",
    tags$ul(
      tags$li(
        strong("Normality of the residuals: "), span("Shapiro-Wilk test (", .noWS = "after"),
        ref_link("Shapiro and Wilk, 1965", "shapiro"), span(") on the residuals of the one-way model ", .noWS = "before"),
        "(each value minus the mean of its group). The ANOVA and the t-test assume that these ",
        "residuals follow a normal distribution. A single test per variable is used: ",
        "testing each group separately would multiply the tests (with 6 groups, about one chance in ",
        "four of rejecting normality by chance alone). The tests in each group are given as a ",
        "description only."
      ),
      tags$li(
        strong("Homogeneity of variances: "), span("Levene test centered on the medians (", .noWS = "after"),
        ref_link("Brown and Forsythe, 1974", "brown_forsythe"), span("), robust when the data are ", .noWS = "before"),
        "not normal."
      ),
      tags$li(
        strong("Threshold: "), "an assumption is not rejected when p > 0.05."
      )
    ),
    p(class = "warning-text",
      "With few individuals per group, these tests have little power: ",
      "a non-significant test does not prove that the assumption holds. The ",
      strong("Statistical models"), " module (generalized linear models) does not need these ",
      "preliminary tests.")
  ),

  stats_section(
    "2. Potential outliers",
    p(
      "Values below Q1 \u2212 1.5 IQR or above Q3 + 1.5 IQR of their group (Tukey's rule) are listed ",
      "in tab 02. They are never removed automatically: a value should be removed only for a ",
      "documented technical or biological reason (pipetting error, damaged sample...), not ",
      "because it is extreme. Check the corresponding wells in the assay module."
    )
  ),

  stats_section(
    "3. Global test",
    tags$ul(
      tags$li(
        strong("2 groups: "), "Student t-test when the residuals are normal and the variances ",
        span("homogeneous, Welch t-test when the residuals are normal and the variances differ (", .noWS = "after"),
        ref_link("Welch, 1947", "welch"), span("), Wilcoxon-Mann-Whitney test when the residuals are ", .noWS = "before"),
        span("not normal (", .noWS = "after"), ref_link("Mann and Whitney, 1947", "mann_whitney"), span(").", .noWS = "before")
      ),
      tags$li(
        strong("More than 2 groups: "), "one-way ANOVA when the residuals are normal and the ",
        "variances homogeneous; Welch ANOVA when the residuals are normal and the variances differ ",
        span("(", .noWS = "after"), ref_link("Welch, 1951", "welch1951"), span("); Kruskal-Wallis test when the residuals are not ", .noWS = "before"),
        span("normal (", .noWS = "after"), ref_link("Kruskal and Wallis, 1952", "kruskal"), span(").", .noWS = "before")
      )
    ),
    p("The automatic choice can be replaced by parametric or non-parametric tests in the menu below the tabs.")
  ),

  stats_section(
    "4. Pairwise comparisons (more than 2 groups)",
    tags$ul(
      tags$li(
        strong("After an ANOVA: "), span("Tukey HSD test for all pairs (", .noWS = "after"),
        ref_link("Tukey, 1949", "tukey"), span("); Dunnett test for each group vs the reference (", .noWS = c("before", "after")),
        ref_link("Dunnett, 1955", "dunnett"), span("), designed for comparisons with a control and more ", .noWS = "before"),
        "powerful than Tukey for these comparisons."
      ),
      tags$li(
        strong("After a Welch ANOVA: "), span("Games-Howell test (", .noWS = "after"),
        ref_link("Games and Howell, 1976", "games_howell"), span("), which does not assume equal variances.", .noWS = "before")
      ),
      tags$li(
        strong("After a Kruskal-Wallis test: "), span("Dunn tests (", .noWS = "after"),
        ref_link("Dunn, 1964", "dunn1964"), span("), p-values adjusted with the Holm method by default (", .noWS = c("before", "after")),
        ref_link("Holm, 1979", "holm"), span("), or Benjamini-Hochberg (", .noWS = c("before", "after")),
        ref_link("Benjamini and Hochberg, 1995", "benjamini"), span("), or Bonferroni.", .noWS = "before")
      ),
      tags$li(
        strong("Correction for multiple comparisons: "), "the Tukey, Dunnett and Games-Howell tests ",
        "include their own correction; the choice of the correction applies to the Dunn tests only."
      ),
      tags$li(
        strong("Option 'Show the differences only if the global test is significant' (menu 'Edit the graph' of tab 02): "),
        "letters and stars are shown only when the global test is significant, the usual two-step ",
        "practice. The pairwise tests already control the risk of false positives on their own: ",
        "unchecking the option is also valid, and slightly more powerful."
      )
    )
  ),

  stats_section(
    "5. Reading the graph",
    tags$ul(
      tags$li(
        strong("Letters (all pairs, more than 2 groups): "), "two groups that share a ",
        span("letter are not significantly different (", .noWS = "after"),
        ref_link("Piepho, 2004", "piepho"), span("). By default, the group with the highest mean (arithmetic mean, ", .noWS = "before"),
        "also after a Kruskal-Wallis test) gets the letter 'a' (option: order of the groups). ",
        "Only the shared letters carry meaning: the letters are not a statistical ranking."
      ),
      tags$li(
        strong("Stars (2 groups, or each group vs the reference): "),
        "* p < 0.05, ** p < 0.01, *** p < 0.001; ns: not significant (p \u2265 0.05). The significance ",
        "threshold is 0.05 by default; it can be changed in the settings (a stricter threshold ",
        "turns the p-values above it into ns)."
      ),
      tags$li(
        strong("Mean and 95% confidence interval: "), "better suited to parametric tests ",
        "(t-test, ANOVA, Tukey, Dunnett, Games-Howell), which compare means."
      ),
      tags$li(
        strong("Boxplot: "), "median, quartiles and extent of the values; better suited to ",
        "non-parametric tests (Wilcoxon-Mann-Whitney, Kruskal-Wallis, Dunn), which compare ",
        "ranks, i.e., the position of the distributions, which is best summarized by the medians."
      )
    )
  )
)


uni_tab_ui <- function(example = FALSE) tabPanel(
  "Univariate tests",

  br(),

  h1("Univariate tests"),

  p(
    "Comparison of groups for each variable, using the conventional statistical approach: ",
    "assumption tests (normality, homogeneity of variances), global test and pairwise comparisons. ",
    "See tab ", strong("00. Statistical strategy"), " for the justification of every step."
  ),

  div(class = "settings-below-tabs", conditionalPanel(
    condition = "output.uni_has_data && ['02. Statistical tests', '03. Summary'].indexOf(input.uni_tabs) >= 0",
    div(
      class = "formula-box settings-compact",
      fluidRow(
        column(3, selectInput("uni_variable", "Variable", choices = character(0))),
        column(3, class = "settings-shift", radioButtons(
          "uni_comparisons", "Pairwise comparisons",
          choices = c("All pairs" = "all", "Each group vs reference" = "reference"),
          selected = "all"
        )),
        column(3, conditionalPanel(
          condition = "input.uni_comparisons == 'reference'",
          selectInput("uni_reference", "Reference group", choices = character(0))
        )),
        column(3, selectInput("uni_alpha", "Significance threshold (\u03b1)", choices = UNI_ALPHA_CHOICES,
                              selected = "0.05"))
      ),
      fluidRow(
        column(3, selectInput("uni_test", "Type of tests", choices = UNI_TEST_CHOICES, selected = "auto")),
        column(3, conditionalPanel(
          condition = "input.uni_test != 'parametric'",
          selectInput("uni_p_adjust", "Correction of the p-values (Dunn tests)", choices = UNI_P_ADJUST, selected = "holm")
        ))
      )
    )
  )),

  bs4Dash::tabsetPanel(

    id = "uni_tabs",
    selected = "01. Data Import",

    tabPanel("00. Statistical strategy", br(), uni_strategy_ui()),

    ## Tab 01 - Data import ---------------------------------------------------

    tabPanel(
      "01. Data Import",

      br(),

      div(
        class = "nomenclature-box",
        div(class = "nomenclature-title", "Table format"),
        tags$ul(
          tags$li(strong("Column "), code("Sample"), span(": individual identifier (one row per individual).", .noWS = "before")),
          tags$li(strong("Column "), code("Group"), " (or ", code("Groupe"), span(", ", .noWS = "before"), code("Condition"), " or ", code("Site"), span(", used in this order of priority): group of the individual, i.e., the experimental condition (e.g., ", .noWS = "before"),
                  code("Control"), span(") or sampling site / station.", .noWS = "before")),
          tags$li(strong("Column "), code("Tank"), " (optional): not used by the univariate tests (each individual is an experimental unit)."),
          tags$li(strong("Following columns: "), "one column per variable, one numeric value per cell."),
          tags$li(strong("File formats: "), code(".csv"), " / ", code(".txt"), " or ", code(".xlsx"), " / ", code(".xls"),
                  " (first sheet): same table as in the Statistical models module.")
        )
      ),

      if (example) example_files_note(EXAMPLE_SETTINGS$stats_file),
      div(class = "input-third", fileInput("uni_data_file", "Upload the data table", accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"))),
      uiOutput("uni_import_status"),
      hr(),
      h2("Invalid values replaced by NA"),
      DTOutput("uni_replaced_table"),
      hr(),
      h2("Imported data"),
      DTOutput("uni_data_table")
    ),

    ## Tab 02 - Statistical tests ---------------------------------------------

    tabPanel(
      "02. Statistical tests",

      br(),
      h2("Summary of the statistical results", class = "section-toggle"),
      uiOutput("uni_decision"),

      hr(),
      h2("Graph"),
      graph_style_ui(
        "uni_", colour_note = "The colors of the groups apply to the graphs of tabs 02 and 05 (export).",
        options = graph_fold(
          "Type of graph and values shown", open = TRUE,
          fluidRow(
            column(4, radioButtons(
              "uni_plot_type", "Type of graph",
              choices = c("Mean and 95% confidence interval" = "mean_ci", "Boxplot" = "box"),
              selected = "mean_ci"
            ),
            radioButtons("uni_letter_order", "Order of the letters", choices = LETTER_ORDER_CHOICES,
                         selected = "mean")),
            column(8,
                   checkboxInput("uni_show_points", "Show individual values (biological replicates)", TRUE),
                   checkboxInput("uni_show_test", "Show the result of the global test above the graph", TRUE),
                   checkboxInput("uni_protected", "Show the differences only if the global test is significant", TRUE))
          )
        )
      ),
      hover_plot_output("uni_plot", height = "620px"),
      br(),
      figure_download_ui("uni_plot_dl"),

      hr(),
      h2("Values used and potential outliers (Tukey's rule)"),
      uiOutput("uni_outliers_note"),
      p(class = "graph-options-note",
        "To remove a value from the analysis of this variable only (the other variables of the ",
        "individual are kept), select its row, give the reason, then click 'Remove selected values'."),
      DTOutput("uni_values_table"),
      br(),
      actionButton("uni_remove_values", "Remove selected values", class = "btn-remove"),
      actionButton("uni_undo_values", "Undo last removal", class = "btn-undo"),
      actionButton("uni_restore_values", "Restore all values of this variable", class = "btn-undo"),
      br(), br(),
      textInput("uni_removal_reason", "Reason for the removal (recorded in the export)", value = "",
                width = "100%", placeholder = "e.g., absorbance below the limit of quantification"),
      h3("Removed values (all variables)"),
      DTOutput("uni_excluded_table"),

      hr(),
      h2("Descriptive statistics"),
      DTOutput("uni_descriptive_table"),

      hr(),
      h2("Assumption tests"),
      h3("Normality of the residuals (Shapiro-Wilk)"),
      DTOutput("uni_shapiro_resid_table"),
      h3("Normality in each group (description only)"),
      DTOutput("uni_shapiro_table"),
      h3("Homogeneity of variances (Levene)"),
      DTOutput("uni_levene_table"),

      hr(),
      h2("Global test"),
      DTOutput("uni_global_table"),

      hr(),
      h2("Pairwise comparisons"),
      uiOutput("uni_posthoc_method"),
      DTOutput("uni_pairwise_table")
    ),

    ## Tab 03 - Summary --------------------------------------------------------

    tabPanel(
      "03. Summary",
      br(),
      h2("Summary of the tests (all variables)"),
      p(em("Same settings as in the menu below the tabs (comparisons, reference, tests, correction).")),
      div(class = "table-open", DTOutput("uni_summary_table"))
    ),

    ## Tab 04 - Figure composer ---------------------------------------------

    tabPanel("04. Figure composer", figure_composer_ui("uni_")),

    ## Tab 05 - Export ----------------------------------------------------------

    tabPanel(
      "05. Export",
      br(),
      h2("Export results"),
      checkboxGroupInput(
        "uni_export_sheets",
        "Sheets to export (each sheet gathers all variables)",
        choices = c(
          "Imported Data" = "data",
          "Summary" = "summary",
          "Descriptive Statistics" = "descriptive",
          "Normality Tests" = "shapiro",
          "Potential Outliers" = "outliers",
          "Removed Values" = "excluded",
          "Homogeneity of Variances" = "levene",
          "Global Tests" = "global",
          "Pairwise Comparisons" = "pairwise",
          "Letters / Stars of the Graphs" = "letters",
          "Analysis Parameters" = "parameters"
        ),
        selected = c("summary", "descriptive", "shapiro", "excluded", "levene", "global", "pairwise", "letters", "parameters")
      ),
      download_location_note(),
      downloadButton("uni_download_results", "Download selected results"),
      hr(),
      h2("Export graphs"),
      p("Graphs of all the variables, with the current settings, graph type and appearance."),
      fluidRow(
        column(6, downloadButton("uni_download_graphs_pdf", "Download all graphs (PDF, one page per graph)")),
        column(6, downloadButton("uni_download_graphs_png", "Download all graphs (PNG, 300 DPI, ZIP folder)"))
      )
    )
  )
)
