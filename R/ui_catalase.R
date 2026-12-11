# UI - Catalase activity (Shiny module "cat") ==============================
# The assay is done in spectrophotometer cuvettes, one sample at a time:
# no plate layout. Steps: data import (files, final volume and
# measurement table), enzyme activity, specific activity, export.

cat_tab_ui <- function(example = FALSE) {
  ns <- NS("cat")
  np <- ns("")
  ex <- EXAMPLE_SETTINGS$catalase

  tagList(
    h1("Catalase activity (CAT)"),

    p(
      span("Complete workflow for the determination of catalase activity (", .noWS = "after"),
      ref_link("Claiborne, 1985", "claiborne"), span(").", .noWS = "before")
    ),

    bs4Dash::tabsetPanel(

      ## Tab 01 - Data import ---------------------------------------------------

      tabPanel(
        "01. Data Import",
        br(),

        div(
          class = "nomenclature-box",

          div(class = "nomenclature-title", "Nomenclature"),

          tags$ul(
            tags$li(
              strong("Blank: "), code("Blank"),
              " (at least one measurement, required for the blank correction)."
            ),
            tags$li(
              strong("Samples: "), "any name chosen by the user. ",
              "Use the same SampleIDs as in the protein file (or the Proteins ",
              "module), so that protein concentrations can be matched ",
              "automatically to calculate the specific activity (tab 03. Specific Activity)."
            ),
            tags$li(
              strong("Technical replicates: "),
              "replicate measurements of the same sample (same volume of extract and same dilution factor) must use the same SampleID."
            )
          )
        ),

        h2("Data import and preprocessing"),

        p(
          "The catalase assay is based on a kinetic measurement. ",
          "Time values are converted automatically from seconds to minutes."
        ),

        radioButtons(
          ns("import_type"),
          "Format of the data",
          choices = c(
            "One file per sample" = "files",
            "A single file with the data of all the samples" = "combined"
          ),
          selected = if (example) "combined" else "files",
          width = "100%"
        ),

        conditionalPanel(
          condition = sprintf("input['%s'] == 'files'", ns("import_type")),
          div(class = "input-third", fileInput(ns("files"), "Upload the data file(s)", multiple = TRUE, accept = DATA_FILE_ACCEPT)),
          p(em(
            "Select all the files at once (Ctrl/Cmd + A in the file window). ",
            "The name of each file, without its extension, is the name of the measurement."
          ))
        ),

        conditionalPanel(
          condition = sprintf("input['%s'] == 'combined'", ns("import_type")),
          div(class = "input-third", fileInput(ns("combined_file"), "Upload the data file", accept = DATA_FILE_ACCEPT)),
          uiOutput(ns("sheet_ui")),
          p(em(
            "Expected layout: a time column ('Time/s') followed by one absorbance ",
            "column per measurement; the name of each measurement is written in ",
            "the row above the header ('Time/s', 'Abs', 'Abs'...), as in the ",
            "files that combine several exports of the spectrophotometer."
          ))
        ),

        if (example) example_files_note(ex$file),

        h3("Volumes in the cuvette"),

        fluidRow(
          column(
            4,
            numericInput(
              ns("total_volume"), HTML("Final volume in the cuvette, V<sub>total</sub> (\u00b5L)"),
              value = CAT_DEFAULTS$total_volume, min = 0, step = 10
            )
          )
        ),

        p(em(
          "Default values from the laboratory protocol: 5 \u00b5L of extract made up ",
          "to 500 \u00b5L with the reaction buffer. The volume of extract of each ",
          "measurement is entered in the measurement table below."
        )),

        actionButton(ns("import_data"), "Import and validate data", class = "btn-primary"),

        br(), br(),

        h3("Import summary"),
        tableOutput(ns("import_summary")),
        uiOutput(ns("import_notes")),

        h2("Measurement table"),

        p(
          "One row per measurement. Check and complete the ", strong("SampleID"),
          span(" (", .noWS = "after"), code("Blank"), " for the blank; the same SampleID for the technical ",
          "replicates), the ", strong("volume of extract"), " in the cuvette (\u00b5L) and the ",
          strong("dilution factor"), span(" of the extract before the assay (", .noWS = "after"), code("1"),
          " = no dilution; ", code("16"), " or ", code("1/16"), " = 16-fold dilution)."
        ),

        rHandsontableOutput(ns("measurement_table")),
        br(),
        uiOutput(ns("measurement_message")),

        bs4Dash::tabsetPanel(
          tabPanel(
            "Long format", br(),
            downloadButton(ns("download_clean_long"), "Download long format"),
            br(), br(),
            DTOutput(ns("clean_long_table"))
          ),
          tabPanel(
            "Wide format", br(),
            downloadButton(ns("download_clean_wide"), "Download wide format"),
            br(), br(),
            DTOutput(ns("clean_wide_table"))
          )
        )
      ),


      ## Tab 02 - Enzyme activity -----------------------------------------------

      tabPanel(
        "02. Enzyme Activity",
        br(),

        h2("CAT activity"),

        div(
          class = "formula-box",
          h3("Principle of the assay"),
          p(
            "Catalase decomposes hydrogen peroxide into water and oxygen ",
            "(2 H\u2082O\u2082 \u2192 2 H\u2082O + O\u2082). The decrease in the ",
            "absorbance of H\u2082O\u2082 at 240 nm is followed in a quartz cuvette ",
            "(kinetic run of 120 s). The decrease slows down as H\u2082O\u2082 is consumed: ",
            "the activity is calculated from the initial, near-linear part of the decrease. 1 U of catalase decomposes 1 \u00b5mol of H\u2082O\u2082 per minute."
          )
        ),

        div(
          class = "formula-box",
          h3("Calculation steps of the catalase activity"),

          calc_step(
            1, "Slope of each measurement",
            "Slope = \u0394Abs / \u0394t",
            "The slope is negative (H\u2082O\u2082 is decomposed).",
            extra = param_table(list(
              c("Slope", "a.u./min", "Slope of the linear regression of the absorbance against time, over the regression window (see below)."),
              c("\u0394Abs", "a.u.", "Change in absorbance in the cuvette."),
              c("\u0394t", "min", "Time interval.")
            ))
          ),

          calc_step(
            2, "Blank correction",
            "Corrected slope = Slope<sub>sample</sub> \u2212 mean slope<sub>Blank</sub>",
            "The mean slope of the Blank measurements (spontaneous decomposition of ",
            "H\u2082O\u2082) is subtracted from the slope of every sample."
          ),

          calc_step(
            3, "Rate of H\u2082O\u2082 decomposition",
            "\u0394[H<sub>2</sub>O<sub>2</sub>]/\u0394t = \u2212 Corrected slope / (\u03b5 \u00d7 l)",
            "Beer-Lambert law (the minus sign gives a positive rate of decomposition). ",
            "In the tables, this rate is shown in mM/min (\u00d7 1000), for readability.",
            extra = param_table(list(
              c("\u0394[H<sub>2</sub>O<sub>2</sub>]/\u0394t", "M/min", "Rate of H<sub>2</sub>O<sub>2</sub> decomposition in the cuvette."),
              c("Corrected slope", "a.u./min", "Slope of the sample minus the mean slope of the Blank measurements (step 2)."),
              c("\u03b5", "M\u207b\u00b9\u00b7cm\u207b\u00b9", "Molar extinction coefficient of H<sub>2</sub>O<sub>2</sub> at 240 nm."),
              c("l", "cm", "Optical path length of the cuvette.")
            ))
          ),

          calc_step(
            4, "Activity in the cuvette",
            "CAT activity<sub>cuvette</sub> = \u0394[H<sub>2</sub>O<sub>2</sub>]/\u0394t \u00d7 V<sub>total</sub> \u00d7 10<sup>6</sup>",
            "10", tags$sup("6"), " converts mol into \u00b5mol.",
            extra = param_table(list(
              c("CAT activity<sub>cuvette</sub>", "U", "Amount of H<sub>2</sub>O<sub>2</sub> decomposed per minute in the cuvette (1 U = 1 \u00b5mol/min)."),
              c("\u0394[H<sub>2</sub>O<sub>2</sub>]/\u0394t", "M/min", "Rate of H<sub>2</sub>O<sub>2</sub> decomposition (step 3)."),
              c("V<sub>total</sub>", "L", "Final volume in the cuvette (tab 01. Data Import).")
            ))
          ),

          calc_step(
            5, "Activity of the extract",
            "CAT activity<sub>undiluted extract</sub> = CAT activity<sub>cuvette</sub> / V<sub>sample</sub> \u00d7 Dilution factor",
            extra = param_table(list(
              c("CAT activity<sub>undiluted extract</sub>", CAT_ACTIVITY_UNIT, "Activity of the undiluted extract."),
              c("CAT activity<sub>cuvette</sub>", "U", "Activity in the cuvette (step 4)."),
              c("V<sub>sample</sub>", "mL", "Volume of extract in the cuvette (measurement table, tab 01. Data Import)."),
              c("Dilution factor", "-", "Dilution factor of the extract before the assay (tab 01. Data Import; 1 = no dilution).")
            ))
          ),

          p(em(AU_NOTE))
        ),

        h3("Linear regression of each measurement"),

        regression_parameters_ui(
          np, CAT_DEFAULTS$window_start, CAT_DEFAULTS$window_end, what = "measurement"
        ),

        div(
          p(HTML(paste0(
            "The absorbance at the start of the kinetics (column <strong>Initial_Abs</strong>) ",
            "should be between ", sprintf("%.1f", CAT_INITIAL_ABS_RANGE[1]), " and ",
            sprintf("%.1f", CAT_INITIAL_ABS_RANGE[2]), ". Repeat the measurement in the ",
            "following cases:"
          ))),
          tags$ul(
            tags$li(strong("Blank outside the range: "), "adjust the concentration of the H\u2082O\u2082 solution used for the assay."),
            tags$li(strong("Sample outside the range: "), "adjust the dilution or the volume of the extract used for the assay.")
          )
        ),

        actionButton(ns("run_regression"), "Run linear regression", class = "btn-primary"),

        br(), br(),

        uiOutput(ns("r2_warning")),
        uiOutput(ns("initial_abs_warning")),

        strong(
          "Optional: you can remove some measurements that do not meet the R\u00b2 ",
          "threshold by selecting the corresponding rows and then clicking ",
          "the button \"Remove selected measurements\"."
        ),

        br(), br(),

        DTOutput(ns("regression_table")),

        br(),

        actionButton(ns("remove_regression"), "Remove selected measurements", class = "btn-remove"),
        actionButton(ns("undo_regression"), "Undo last removal", class = "btn-undo"),

        br(), br(),

        kinetic_view_ui(np, "kinetic", what = "measurement"),

        h3("Blank correction"),
        verbatimTextOutput(ns("mean_blank_slope")),
        DTOutput(ns("blank_table")),

        br(),

        h3("Calculation parameters"),

        fluidRow(
          column(
            4,
            numericInput(
              ns("extinction_coefficient"),
              HTML("Molar extinction coefficient of H<sub>2</sub>O<sub>2</sub> \u03b5 (M<sup>\u22121</sup>\u00b7cm<sup>\u22121</sup>)"),
              value = CAT_DEFAULTS$epsilon, min = 0, step = 0.1
            )
          ),
          column(
            4,
            numericInput(
              ns("optical_path"), "Optical path length of the cuvette l (cm)",
              value = CAT_DEFAULTS$path, min = 0, step = 0.1
            )
          )
        ),

        p(em(
          "Default values from the laboratory protocol: \u03b5 = ", CAT_DEFAULTS$epsilon,
          " M\u207b\u00b9\u00b7cm\u207b\u00b9 (H\u2082O\u2082 at 240 nm), l = ",
          CAT_DEFAULTS$path, " cm. The volumes are entered in tab 01. Data Import."
        )),

        check_details(
          "Check the volumes and dilution factors (entered in tab 01. Data Import)",
          tableOutput(ns("measurement_preview"))
        ),

        actionButton(ns("calculate_activity"), "Calculate catalase activity", class = "btn-primary"),

        br(), br(),

        uiOutput(ns("activity_warning")),

        h3("Technical replicate results"),

        p(strong(
          "Optional: you can remove some measurements before calculating the ",
          "mean activity by selecting the corresponding rows and then clicking ",
          "the button \"Remove selected technical replicates\"."
        )),

        DTOutput(ns("replicate_table")),
        br(),
        actionButton(ns("remove_replicates"), "Remove selected technical replicates", class = "btn-remove"),
        actionButton(ns("undo_replicates"), "Undo last removal", class = "btn-undo"),

        br(), br(),

        h3("Mean results"),
        p(em(
          "N_measurements: number of measurements (technical replicates) used in the mean. ",
          "Technical replicates are the measurements of the same SampleID with the same volume ",
          "of extract and the same dilution factor: the measurements of a sample made with ",
          "different volumes or dilutions are not averaged (one row per volume and dilution)."
        )),
        uiOutput(ns("volumes_warning")),
        DTOutput(ns("mean_table"))
      ),


      ## Tab 03 - Specific activity ---------------------------------------------

      tabPanel(
        "03. Specific Activity",
        br(),

        div(
          class = "formula-box",
          h3("Calculation of the specific activity:"),
          div(
            class = "formula",
            HTML("CAT specific activity = Mean CAT activity<sub>undiluted extract</sub> / [Proteins]")
          ),
          param_table(list(
            c("CAT specific activity", CAT_SPECIFIC_UNIT, "Activity per mg of protein."),
            c("Mean CAT activity<sub>undiluted extract</sub>", CAT_ACTIVITY_UNIT, "Mean of the technical replicates (tab 02. Enzyme Activity)."),
            c("[Proteins]", "mg/mL", "Protein concentration of the undiluted extract.")
          )),
          p(
            "This is the protocol formula, CAT activity", tags$sub("cuvette"), " / (C", tags$sub("prot"),
            " \u00d7 V", tags$sub("sample"), span("), rewritten per mL of extract.", .noWS = "before")
          ),
          p(
            "[Proteins] are matched to each sample by its SampleID. They must ",
            "be those of the undiluted extract, as calculated by the ",
            "Proteins module."
          )
        ),

        protein_source_ui(np),

        actionButton(ns("calculate_specific_activity"), "Calculate specific activity", class = "btn-primary"),

        br(), br(),

        uiOutput(ns("specific_activity_message")),

        br(),

        DTOutput(ns("specific_activity_table"))
      ),


      ## Tab 04 - Export --------------------------------------------------------

      tabPanel(
        "04. Export",
        br(),

        h2("Export results"),

        p("Select the analysis stages that you want to include in the Excel workbook."),

        checkboxGroupInput(
          ns("export_sheets"),
          "Sheets to export",
          choices = c(
            "Measurement Table (SampleIDs, volumes and dilution factors)" = "measurements",
            "Clean Data - Long Format" = "clean_long",
            "Clean Data - Wide Format" = "clean_wide",
            "Linear Regression" = "regression",
            "Blank Correction" = "blank",
            "Technical Replicate Results" = "replicate",
            "Mean Results" = "mean",
            "Specific Activity" = "specific",
            "Analysis Parameters" = "parameters"
          ),
          selected = c("measurements", "replicate", "mean", "specific", "parameters")
        ),

        downloadButton(ns("download_results"), "Download selected results")
      )
    )
  )
}
