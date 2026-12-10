# UI - Proteins module content ================================================

proteins_tab_ui <- function(example = FALSE) tabPanel(
  "Proteins",

  br(),

  h1("Protein concentration"),

  p(
    span("Complete workflow for protein quantification (", .noWS = "after"),
    ref_link("Bradford, 1976", "bradford"), span(").", .noWS = "before")
  ),

  bs4Dash::tabsetPanel(

    ## Tab 01 - Plate layouts -------------------------------------------------

    tabPanel(
      "01. Plate Layout",

      br(),

      layout_source_ui("prot_"),


      div(
        class = "nomenclature-box",

        div(
          class = "nomenclature-title",
          "Plate nomenclature"
        ),

        tags$ul(
          tags$li(
            strong("Blank: "),
            code("Blank"),
            " (0 mg/mL of protein)"
          ),

          tags$li(
            strong("Standards: "),
            code("Std"),
            " followed by the concentration of bovine serum albumin (BSA) in mg/mL: ",
            code("Std0.2"), span(", ", .noWS = "before"),
            code("Std0.4"), span(", ", .noWS = "before"),
            code("Std0.6"), span(", ", .noWS = "before"),
            code("Std1.0"), span(", ", .noWS = "before"),
            code("Std1.5"), span(", ", .noWS = "before"),
            code("Std2.0")
          ),

          tags$li(
            strong("Samples: "),
            "any name chosen by the user."
          ),

          tags$li(
            strong("Technical replicates: "),
            "replicate wells of the same sample must use the same SampleID."
          )
        )
      ),

      h2("Plate(s)"),

      samples_plates_ui(
        "prot_", "plate_smp_table", "validate_plate_smp", "plate_smp_status",
        help = "Enter or paste the Blank, Std and sample identifiers directly into the 96-well plate.",
        n = if (example) 1 + length(EXAMPLE_SETTINGS$proteins$smp_layouts) else 1,
        brush_labels = c("Blank", "Std0.2", "Std0.4", "Std0.6", "Std1.0", "Std1.5", "Std2.0"),
        plate_label = "Plate",
        intro = p(em(
          "All the technical replicates of a sample must be on the same plate. With ",
          "several plates, the wells are named 'P<plate>-<well>' (e.g., P2-A01) in ",
          "the result tables."
        ))
      ),

      hr(),

      sample_table_ui("prot_", with_volume = FALSE)
    ),


    ## Tab 02 - Data import ---------------------------------------------------

    tabPanel(
      "02. Data Import",

      br(),

      h2("Data import and preprocessing"),

      p(
        "The Bradford assay is an end-point measurement: ",
        "one absorbance value is expected for each well."
      ),

      if (example) example_files_note(c(EXAMPLE_SETTINGS$proteins$cal_file, EXAMPLE_SETTINGS$proteins$smp_files)),

      samples_files_ui("prot_", "samples_file", "Upload the data file", plate_label = "plate"),

      actionButton(
        "prot_import_data",
        "Import and validate data",
        class = "btn-primary"
      ),

      br(), br(),

      h3("Import summary"),
      tableOutput("prot_import_summary"),

      h3("Well consistency check"),
      verbatimTextOutput("prot_well_check"),

      bs4Dash::tabsetPanel(

        tabPanel(
          "Calibration wells - long format", br(),
          downloadButton(
            "prot_download_cal_long",
            "Download long format"
          ),
          br(), br(),
          DTOutput("prot_cal_long_table")
        ),

        tabPanel(
          "Calibration wells - wide format", br(),
          downloadButton(
            "prot_download_cal_wide",
            "Download wide format"
          ),
          br(), br(),
          DTOutput("prot_cal_wide_table")
        ),

        tabPanel(
          "All wells - long format", br(),
          downloadButton(
            "prot_download_smp_long",
            "Download long format"
          ),
          br(), br(),
          DTOutput("prot_smp_long_table")
        ),

        tabPanel(
          "All wells - wide format", br(),
          downloadButton(
            "prot_download_smp_wide",
            "Download wide format"
          ),
          br(), br(),
          DTOutput("prot_smp_wide_table")
        )
      )
    ),


    ## Tab 03 - Calibration curve ---------------------------------------------

    tabPanel(
      "03. Calibration Curve",

      br(),

      h2("BSA calibration curve"),

      div(
        class = "formula-box",

        h3("Calculation steps of the calibration curve"),

        calc_step(
          1, "Blank correction",
          "Abs<sub>corrected</sub> = Abs<sub>well</sub> \u2212 mean Abs<sub>Blank</sub>",
          "The mean absorbance of the Blank wells of the plate of the curve is ",
          "subtracted from the absorbance of every well. With several plates of ",
          "standards, one curve is calculated per plate."
        ),

        calc_step(
          2, "Calibration curve",
          "Abs<sub>corrected</sub> = a \u00d7 [BSA] + b",
          "Linear regression fitted on the individual wells of the standards ", "(and of the Blank wells as the 0 mg/mL point if the box below is checked).",
          extra = param_table(list(
            c("Abs<sub>corrected</sub>", "a.u.", "Blank-corrected absorbance of the well (step 1)."),
            c("[BSA]", "mg/mL", "Concentration of the BSA standard."),
            c("a", "a.u.\u00b7mL/mg", "Slope of the calibration curve."),
            c("b", "a.u.", "Intercept of the calibration curve.")
          ))
        ),

        p(em(AU_NOTE))
      ),

      h3("Calibration parameters"),

      checkboxInput(
        "prot_include_blank",
        "Include Blank wells as the 0 mg/mL point of the regression",
        value = FALSE
      ),

      p(em(
        "Not recommended: the Bradford assay standard curve is not linear below the ",
        "lowest standard (0.2 mg/mL), so the 0 mg/mL point is not included by default."
      )),

      div(class = "input-third", numericInput(
        "prot_r2_threshold",
        "R\u00b2 threshold",
        value = DEFAULT_R2_THRESHOLD,
        min = 0,
        max = 1,
        step = 0.01
      )),

      p(em(R2_RULE_TEXT)),

      actionButton(
        "prot_calculate_calibration",
        "Calculate calibration curve",
        class = "btn-primary"
      ),

      br(),
      br(),

      uiOutput("prot_cal_curve_ui"),

      uiOutput("prot_cal_message"),

      h3("Regression parameters"),
      tableOutput("prot_cal_parameters"),

      h3("Calibration curve"),
      hover_plot_output("prot_cal_plot", height = "450px", menu = TRUE),
      br(),

      figure_download_ui("prot_cal_plot_dl"),

      br(),
      br(),

      h3("Calibration wells"),

      strong(
        "Optional: you can remove some calibration wells by ",
        "selecting the corresponding rows and then clicking the ",
        "button \"Remove selected wells\"."
      ),

      br(),
      br(),

      DTOutput("prot_cal_table"),

      br(),

      actionButton(
        "prot_remove_cal_points",
        "Remove selected wells",
        class = "btn-remove"
      ),
      actionButton(
        "prot_undo_cal_points",
        "Undo last removal",
        class = "btn-undo"
      )
    ),


    ## Tab 04 - Protein concentration -----------------------------------------

    tabPanel(
      "04. Protein Concentration",

      br(),

      h2("Protein concentration of the samples"),

      div(
        class = "formula-box",

        h3("Calculation steps of the protein concentration"),

        calc_step(
          1, "Blank correction",
          "Abs<sub>corrected</sub> = Abs<sub>sample</sub> \u2212 mean Abs<sub>Blank</sub>",
          "Mean absorbance of the Blank wells of the plate (or of the plate of ",
          "its calibration curve if the plate has no Blank well)."
        ),

        calc_step(
          2, "Concentration read on the calibration curve",
          "[Proteins]<sub>read</sub> = (Abs<sub>corrected</sub> \u2212 b) / a",
          "The wells read outside the range of the standards are flagged.",
          extra = param_table(list(
            c("[Proteins]<sub>read</sub>", "mg/mL", "Protein concentration read on the calibration curve."),
            c("Abs<sub>corrected</sub>", "a.u.", "Blank-corrected absorbance of the sample well (step 1)."),
            c("a", "a.u.\u00b7mL/mg", "Slope of the calibration curve (tab 03. Calibration Curve)."),
            c("b", "a.u.", "Intercept of the calibration curve (tab 03. Calibration Curve).")
          ))
        ),

        calc_step(
          3, "Protein concentration of the pure extract",
          "[Proteins] = [Proteins]<sub>read</sub> \u00d7 Dilution factor",
          "Dilution factor of the extract before the assay (table of tab 01. Plate Layout; 1 = no dilution). 1 mg/mL = 1 g/L."
        ),

        p(em(AU_NOTE))
      ),

      h3("Calculation parameters"),

      check_details(
        "Check the dilution factors (entered in tab 01. Plate Layout)",
        tableOutput("prot_sample_table_preview")
      ),

      actionButton(
        "prot_calculate_protein",
        "Calculate protein concentration",
        class = "btn-primary"
      ),

      br(),
      br(),

      verbatimTextOutput("prot_protein_info_text"),
      uiOutput("prot_range_warning"),

      h3("Technical replicate results"),

      range_status_box_ui("Protein concentration read on the curve"),

      p(
        strong(
          "Optional: you can remove some technical replicates before ",
          "calculating the mean protein concentration by selecting ",
          "the corresponding rows and then clicking the button ",
          "\"Remove selected technical replicates\"."
        )
      ),

      uiOutput("prot_negative_warning"),
      DTOutput("prot_replicate_table"),

      br(),

      actionButton(
        "prot_remove_replicates",
        "Remove selected technical replicates",
        class = "btn-remove"
      ),
      actionButton(
        "prot_undo_replicates",
        "Undo last removal",
        class = "btn-undo"
      ),

      br(), br(),

      h3("Mean results"),

      checkboxInput(
        "prot_include_outside",
        "Include the wells outside the calibration range in the means (extrapolated values)",
        value = FALSE
      ),

      p(em(MEAN_COLUMNS_TEXT)),

      p(
        "The ", strong("Mean Results"), " sheet of the Excel export (tab 05. Export) ",
        "can be imported as the protein file in the AChE, GST, SOD and LOOH ",
        "modules to calculate specific activities."
      ),
      DTOutput("prot_mean_table")
    ),


    ## Tab 05 - Export --------------------------------------------------------

    tabPanel(
      "05. Export",

      br(),

      h2("Export results"),

      p(
        "Select the analysis stages that you want to include ",
        "in the Excel workbook."
      ),

      checkboxGroupInput(
        "prot_export_sheets",
        "Sheets to export",

        choices = c(
          "Plate Layout(s)" = "plate_smp",
          "Dilution Factors" = "dilution",
          "Clean Data - Calibration" = "clean_cal",
          "Clean Data - All Wells" = "clean_smp",
          "Calibration Curve (parameters)" = "cal_params",
          "Calibration Curve (figure)" = "cal_figure",
          "Calibration Wells" = "cal_points",
          "Technical Replicate Results" = "replicate",
          "Mean Results (protein file for the other modules)" = "mean",
          "Analysis Parameters" = "parameters"
        ),

        selected = c(
          "cal_params",
          "cal_figure",
          "replicate",
          "mean"
        )
      ),

      downloadButton(
        "prot_download_results",
        "Download selected results"
      )
    )
  )
)
