# UI - SOD activity tab content ============================================

sod_blank_roles_ui <- function() div(
  class = "formula-box",

  h3("Principle of the assay"),

  p(
    "Mercaptoethanol reacts with the Mn-EDTA complex and ",
    "produces superoxide anions (O", tags$sub("2"), tags$sup("\u2022\u2212"),
    span("), which oxidize NADH: the absorbance at 340 nm decreases. SOD ", .noWS = "before"),
    "removes superoxide anions and therefore inhibits NADH oxidation. ",
    "The SOD activity is measured as this % inhibition."
  ),

  tags$ul(
    tags$li(
      strong("Blank1 (with mercaptoethanol): maximal oxidation rate (0% inhibition). "),
      "Its corrected slope is the maximal NADH oxidation rate, i.e., ",
      "100% oxidation = 0% inhibition. It sets the scale used to ",
      "express the % inhibition of every other well."
    ),
    tags$li(
      strong("Blank2 (without mercaptoethanol): background correction. "),
      "No superoxide anion is produced, so its slope reflects the decrease in ",
      "absorbance that is not due to the reaction (spontaneous NADH ",
      "oxidation, instrument drift). The mean Blank2 slope is subtracted ",
      "from every well (Blank1, standards and samples)."
    )
  ),

  p(
    "All slopes are negative (the absorbance decreases): the % inhibition ",
    "is a ratio of two negative slopes, so the sign cancels out."
  ),

  p(
    "Each plate (calibration curve and samples) is corrected with its ",
    "own Blank1 and Blank2 wells."
  )
)


sod_unit_ui <- function() div(
  class = "formula-box",

  h3("Unit of the SOD activity"),

  p(
    "Two different units are used in this tab:"
  ),

  tags$ul(
    tags$li(
      strong("U/mL: unit of SOD activity"), " (result). The unit is based on the ",
      span("50% inhibition of the rate of NADH oxidation under the assay conditions (", .noWS = "after"),
      ref_link("Paoletti et al., 1986", "paoletti"), span("; ", .noWS = "before"), ineris_link(), span("): an extract ", .noWS = "before"),
      "has an activity of 1 U/mL when, loaded at the volume of the standards, it ",
      "inhibits the rate of NADH oxidation by 50%, like the standard at [SOD]",
      tags$sub("50%"), span(".", .noWS = "before")
    ),
    tags$li(
      strong("U std/mL: unit of the SOD standard"), " (commercial unit, ",
      "defined by the supplier of the standard with another assay method). ",
      "The concentrations of the standards, the [SOD] read on the calibration ",
      "curve and [SOD]", tags$sub("50%"), " are expressed in this unit."
    )
  ),

  p(
    "The two units are not equivalent. The calibration curve gives [SOD]",
    tags$sub("50%"), span(", the concentration of standard (U std/mL) giving 50% ", .noWS = "before"),
    "inhibition, which corresponds by definition to 1 U/mL of SOD activity. ",
    "This equivalence is used to convert U std/mL into U/mL."
  )
)


# Regression window, common to all the wells of the calibration and samples
# plates. It is shown in tab 03 and in tab 04: the two pairs of inputs
# are kept identical by the server (see sod_window_sync in server_sod.R).
sod_window_ui <- function(start_id, end_id) {
  tagList(
    p(
      "The % inhibition is a ratio of slopes, so every slope must be calculated ",
      "over the same time range, within the linear part of the kinetics. The ",
      "window below is applied to all wells (the closest kinetic time points are ",
      span("used). A window of at least 10 min is recommended (", .noWS = "after"), ineris_link(), span(").", .noWS = "before")
    ),
    fluidRow(
      column(3, numericInput(start_id, "Start of the window (min)",
                             value = SOD_DEFAULT_WINDOW_START, min = 0, step = 1)),
      column(3, numericInput(end_id, "End of the window (min)",
                             value = SOD_DEFAULT_WINDOW_END, min = 0, step = 1))
    )
  )
}


sod_tab_ui <- function(example = FALSE) tabPanel(
  "SOD activity",

  br(),

  h1("Superoxide dismutase activity (SOD)"),

  p(
    "Complete workflow for the determination of SOD activity by inhibition of ",
    span("NADH oxidation (", .noWS = "after"), ref_link("Paoletti et al., 1986", "paoletti"),
    span("), as adapted to microplates by ", .noWS = "before"), ineris_link(), span(".", .noWS = "before")
  ),

  bs4Dash::tabsetPanel(

    ## Tab 01 - Plate layouts + dilution factors ------------------------------

    tabPanel(
      "01. Plate Layout",

      br(),

      layout_source_ui("sod_"),


      div(
        class = "nomenclature-box",

        div(class = "nomenclature-title", "Plate nomenclature"),

        tags$ul(
          tags$li(
            strong("Blank1: "), code("Blank1"),
            " - Blank with mercaptoethanol. Used as the 100% NADH oxidation ",
            "reference (0% inhibition). At least one Blank1 well is needed ",
            "on each plate (3 or more are recommended)."
          ),
          tags$li(
            strong("Blank2: "), code("Blank2"),
            " - Blank without mercaptoethanol. Used for the background (blank) ",
            "correction of all slopes. At least one Blank2 well is needed on each plate."
          ),
          tags$li(
            strong("Standards: "), code("Std"),
            " followed by the SOD concentration of the standard solution (U std/mL), ",
            "e.g., for the laboratory protocol: ",
            code("Std10"), span(", ", .noWS = "before"), code("Std7"), span(", ", .noWS = "before"), code("Std5"), span(", ", .noWS = "before"),
            code("Std3.5"), span(", ", .noWS = "before"), code("Std2.5"), span(", ", .noWS = "before"), code("Std1.25"), span(", ", .noWS = "before"),
            code("Std0.625"), span(". Duplicates are recommended.", .noWS = "before")
          ),
          tags$li(
            strong("Samples: "), "any name chosen by the user. ",
            "Use the same SampleIDs as in the protein file (or the Proteins module), so that ",
            "protein concentrations can be matched automatically (tab 05. Specific Activity). ",
            "Triplicates are recommended."
          ),
          tags$li(
            strong("Technical replicates: "),
            "replicate wells of the same sample must use the same SampleID."
          ),
          tags$li(
            strong("Optional - same extract at several dilutions: "),
            "add ", code("_d"), " and the dilution factor to the name, e.g., ",
            code("T1I1_d32"), " and ", code("T1I1_d64"), span(". The activities of ", .noWS = "before"),
            "the undiluted extract obtained at each dilution are then compared ",
            "(dilution linearity check, below the table of dilution factors). These names must then match ",
            "those of the protein file."
          )
        )
      ),

      h2("Plate(s)"),

      samples_plates_ui(
        "sod_", "plate_smp_table", "validate_plate_smp", "plate_smp_status",
        help = "Enter or paste the Blank1, Blank2, Std and sample identifiers directly into the 96-well plate.",
        n = if (example) 1 + length(EXAMPLE_SETTINGS$sod$smp_layouts) else 1,
        brush_labels = c("Blank1", "Blank2", "Std10", "Std7", "Std5", "Std3.5", "Std2.5", "Std1.25", "Std0.625"),
        plate_label = "Plate",
        intro = p(em(
          "Each plate needs its own Blank1 and Blank2 wells, and all the technical ",
          "replicates of a sample must be on the same plate. With several plates, ",
          "the wells are named 'P<plate>-<well>' (e.g., P2-A01) in the result tables."
        ))
      ),

      hr(),

      sample_table_ui(
        "sod_",
        with_volume = TRUE,
        default_volume = SOD_DEFAULT_SAMPLE_VOLUME,
        volume_help = paste0(
          " The extract is diluted in phosphate buffer before the assay so ",
          "that its % inhibition falls within the working range (about 10-80%)."
        )
      ),

      h3("Dilution linearity check"),

      uiOutput("sod_dilution_check_message"),
      DTOutput("sod_dilution_check_table")
    ),


    ## Tab 02 - Data import ---------------------------------------------------

    tabPanel(
      "02. Data Import",

      br(),

      h2("Data import and preprocessing"),

      p(
        "The SOD assay is based on a kinetic measurement. ",
        "Time values are converted automatically from seconds to minutes."
      ),

      if (example) example_files_note(c(EXAMPLE_SETTINGS$sod$cal_file, EXAMPLE_SETTINGS$sod$smp_files)),

      samples_files_ui("sod_", "samples_file", "Upload the data file", plate_label = "plate"),

      actionButton(
        "sod_import_data",
        "Import and validate data",
        class = "btn-primary"
      ),

      br(), br(),

      h3("Import summary"),
      tableOutput("sod_import_summary"),

      h3("Well consistency check"),
      verbatimTextOutput("sod_well_check"),

      bs4Dash::tabsetPanel(
        tabPanel(
          "Calibration wells - long format", br(),
          downloadButton("sod_download_cal_long", "Download long format"),
          br(), br(),
          DTOutput("sod_cal_long_table")
        ),
        tabPanel(
          "Calibration wells - wide format", br(),
          downloadButton("sod_download_cal_wide", "Download wide format"),
          br(), br(),
          DTOutput("sod_cal_wide_table")
        ),
        tabPanel(
          "All wells - long format", br(),
          downloadButton("sod_download_smp_long", "Download long format"),
          br(), br(),
          DTOutput("sod_smp_long_table")
        ),
        tabPanel(
          "All wells - wide format", br(),
          downloadButton("sod_download_smp_wide", "Download wide format"),
          br(), br(),
          DTOutput("sod_smp_wide_table")
        )
      )
    ),


    ## Tab 03 - Calibration curve ---------------------------------------------

    tabPanel(
      "03. Calibration Curve",

      br(),

      h2("SOD calibration curve"),

      sod_blank_roles_ui(),

      div(
        class = "formula-box",

        h3("Calculation steps of the calibration curve"),

        calc_step(
          1, "Slope of each well",
          "Slope = \u0394Abs / \u0394t",
          "The slopes are negative (NADH is oxidized).",
          extra = param_table(list(
            c("Slope", "a.u./min", "Slope of the linear regression of the absorbance against time, over the regression window (see below)."),
            c("\u0394Abs", "a.u.", "Change in absorbance of the well."),
            c("\u0394t", "min", "Time interval.")
          ))
        ),

        calc_step(
          2, "Background correction",
          "Corrected slope = Slope \u2212 mean slope<sub>Blank2</sub>",
          "The mean slope of the Blank2 wells (without mercaptoethanol) is ",
          "subtracted from the slope of each well."
        ),

        calc_step(
          3, "% inhibition of each well",
          paste0("% inhibition = (Corrected slope<sub>Blank1</sub> \u2212 Corrected slope<sub>well</sub>)", " / Corrected slope<sub>Blank1</sub> \u00d7 100"),
          "A well that oxidizes NADH half as fast as Blank1 has 50% inhibition.",
          extra = param_table(list(
            c("% inhibition", "%", "Inhibition of the NADH oxidation in the well."),
            c("Corrected slope<sub>Blank1</sub>", "a.u./min", "Mean corrected slope of the Blank1 wells (0% inhibition)."),
            c("Corrected slope<sub>well</sub>", "a.u./min", "Corrected slope of the well (step 2).")
          ))
        ),

        calc_step(
          4, "Calibration curve",
          "log<sub>10</sub>[SOD] = a \u00d7% inhibition + b",
          "Only the standards whose mean % inhibition lies within the working range ", "(default ", SOD_DEFAULT_INHIBITION_MIN, "-", SOD_DEFAULT_INHIBITION_MAX, "%) are used: above 80% inhibition the relationship between ", "% inhibition and log[SOD] becomes asymptotic. ", "The curve is fitted on the individual wells of these standards.",
          extra = param_table(list(
            c("[SOD]", "U std/mL", "Concentration of the SOD standard."),
            c("% inhibition", "%", "% inhibition of the well of the standard (step 3)."),
            c("a", "%<sup>\u22121</sup>", "Slope of the calibration curve."),
            c("b", "-", "Intercept of the calibration curve.")
          ))
        ),

        calc_step(
          5, "[SOD] at 50% inhibition",
          "[SOD]<sub>50%</sub> = 10<sup>(a \u00d7 50 + b)</sup>",
          "By definition, [SOD]", tags$sub("50%"), " corresponds to 1 U/mL of SOD activity.",
          extra = param_table(list(
            c("[SOD]<sub>50%</sub>", "U std/mL", "Concentration of standard giving 50% inhibition."),
            c("a", "%<sup>\u22121</sup>", "Slope of the calibration curve (step 4)."),
            c("b", "-", "Intercept of the calibration curve (step 4).")
          ))
        )
      ),

      h3("Linear regression of each well"),

      sod_window_ui("sod_window_start", "sod_window_end"),

      verbatimTextOutput("sod_cal_window_text"),

      div(class = "input-third", numericInput(
        "sod_cal_well_r2",
        "R\u00b2 threshold (individual well regressions)",
        value = DEFAULT_R2_THRESHOLD,
        min = 0, max = 1, step = 0.01
      )),

      p(em(R2_RULE_TEXT, " The R\u00b2 threshold is not applied to Blank2.")),

      actionButton(
        "sod_run_cal_regression",
        "Run linear regression (calibration wells)",
        class = "btn-primary"
      ),

      br(), br(),

      uiOutput("sod_cal_r2_warning"),

      strong(
        "Optional: you can remove some wells by selecting the ",
        "corresponding rows and then clicking the button ",
        "\"Remove selected wells\"."
      ),
      br(), br(),

      DTOutput("sod_cal_regression_table"),
      br(),
      actionButton("sod_remove_cal_reg_wells", "Remove selected wells", class = "btn-remove"),
      actionButton("sod_undo_cal_wells_1", "Undo last removal", class = "btn-undo"),

      br(), br(),

      kinetic_view_ui("sod_", "cal_kinetic", what = "well"),

      br(),

      h3("Blank correction"),
      verbatimTextOutput("sod_cal_blank_text"),

      h3("Calibration curve"),

      fluidRow(
        column(
          4,
          numericInput(
            "sod_inhibition_min",
            "Working range: minimum mean % inhibition of a standard",
            value = SOD_DEFAULT_INHIBITION_MIN,
            min = 0, max = 100, step = 5
          )
        ),
        column(
          4,
          numericInput(
            "sod_inhibition_max",
            "Working range: maximum mean % inhibition of a standard",
            value = SOD_DEFAULT_INHIBITION_MAX,
            min = 0, max = 100, step = 5
          )
        ),
        column(
          4,
          numericInput(
            "sod_curve_r2",
            "R\u00b2 threshold (calibration curve)",
            value = DEFAULT_R2_THRESHOLD,
            min = 0, max = 1, step = 0.01
          )
        )
      ),

      uiOutput("sod_cal_curve_ui"),

      uiOutput("sod_cal_message"),

      h3("Regression parameters"),
      tableOutput("sod_cal_parameters"),

      hover_plot_output("sod_cal_plot", height = "450px", menu = TRUE),
      p(em(
        "Shaded area: working range ",
        "of % inhibition; open dots: standards excluded from the curve."
      )),

      figure_download_ui("sod_cal_plot_dl"),

      br(), br(),

      h3("[SOD] at 50% inhibition"),
      tableOutput("sod_cal_sod50"),

      h3("Calibration wells"),

      strong(
        "Optional: you can remove some calibration wells by ",
        "selecting the corresponding rows and then clicking the ",
        "button \"Remove selected wells\". Removals made here and in the ",
        "regression table above share the same undo history."
      ),
      br(), br(),

      DTOutput("sod_cal_table"),
      br(),
      actionButton("sod_remove_cal_points", "Remove selected wells", class = "btn-remove"),
      actionButton("sod_undo_cal_wells_2", "Undo last removal", class = "btn-undo")
    ),


    ## Tab 04 - Enzyme activity -----------------------------------------------

    tabPanel(
      "04. Enzyme Activity",

      br(),

      sod_unit_ui(),

      div(
        class = "formula-box",

        h3("Calculation steps of the SOD activity"),

        calc_step(
          1, "% inhibition of each sample well",
          paste0("% inhibition = (Corrected slope<sub>Blank1</sub> \u2212 Corrected slope<sub>sample</sub>)", " / Corrected slope<sub>Blank1</sub> \u00d7 100"),
          "Same as steps 1 to 3 of the calibration curve, with the Blank1 ", "and Blank2 wells of the plate that holds the sample.",
          extra = param_table(list(
            c("% inhibition", "%", "Inhibition of the NADH oxidation in the sample well."),
            c("Corrected slope<sub>Blank1</sub>", "a.u./min", "Mean corrected slope of the Blank1 wells of the plate."),
            c("Corrected slope<sub>sample</sub>", "a.u./min", "Slope of the sample well minus the mean slope of the Blank2 wells of the plate.")
          ))
        ),

        calc_step(
          2, "[SOD] read on the calibration curve",
          "[SOD] = 10<sup>(a \u00d7% inhibition + b)</sup>",
          extra = param_table(list(
            c("[SOD]", "U std/mL", "Concentration of standard giving the same % inhibition as the sample."),
            c("% inhibition", "%", "% inhibition of the sample well (step 1)."),
            c("a", "%<sup>\u22121</sup>", "Slope of the calibration curve (tab 03. Calibration Curve)."),
            c("b", "-", "Intercept of the calibration curve (tab 03. Calibration Curve).")
          ))
        ),

        calc_step(
          3, "SOD activity of the diluted extract",
          paste0("Activity<sub>diluted extract</sub> = [SOD] / [SOD]<sub>50%</sub>", " \u00d7 V<sub>standard</sub> / V<sub>sample</sub>"),
          "[SOD]", tags$sub("50%"), " corresponds to 1 U/mL of SOD activity: dividing [SOD] by [SOD]", tags$sub("50%"), " converts U std/mL (concentration of standard) into U/mL (enzyme activity). ", "V", tags$sub("standard"), " / V", tags$sub("sample"), " = 1 when the same volume of standard and of sample is loaded in the wells.",
          extra = param_table(list(
            c("Activity<sub>diluted extract</sub>", "U/mL", "SOD activity of the (diluted) extract loaded in the well."),
            c("[SOD]", "U std/mL", "Concentration read on the calibration curve (step 2)."),
            c("[SOD]<sub>50%</sub>", "U std/mL", "Concentration of standard giving 50% inhibition (tab 03. Calibration Curve)."),
            c("V<sub>standard</sub>", "\u00b5L", "Volume of standard loaded in the well."),
            c("V<sub>sample</sub>", "\u00b5L", "Volume of (diluted) extract loaded in the well (tab 01. Plate Layout).")
          ))
        ),

        calc_step(
          4, "SOD activity of the undiluted extract",
          "SOD activity<sub>undiluted extract</sub> = Activity<sub>diluted extract</sub> \u00d7 Dilution factor",
          "Dilution factor of the extract before the assay (table of tab 01. Plate Layout; 1 = no dilution)."
        )
      ),

      h3("Linear regression of each well"),

      sod_window_ui("sod_window_start_smp", "sod_window_end_smp"),

      verbatimTextOutput("sod_smp_window_text"),

      div(class = "input-third", numericInput(
        "sod_smp_well_r2",
        "R\u00b2 threshold (individual well regressions)",
        value = DEFAULT_R2_THRESHOLD,
        min = 0, max = 1, step = 0.01
      )),

      p(em(R2_RULE_TEXT, " The R\u00b2 threshold is not applied to Blank2.")),

      actionButton(
        "sod_run_smp_regression",
        "Run linear regression (sample wells)",
        class = "btn-primary"
      ),

      br(), br(),

      uiOutput("sod_smp_r2_warning"),

      strong(
        "Optional: you can remove some wells that do not meet the R\u00b2 ",
        "threshold by selecting the corresponding rows and then clicking ",
        "the button \"Remove selected wells\"."
      ),
      br(), br(),

      DTOutput("sod_smp_regression_table"),
      br(),
      actionButton("sod_remove_smp_reg_wells", "Remove selected wells", class = "btn-remove"),
      actionButton("sod_undo_smp_reg_wells", "Undo last removal", class = "btn-undo"),

      br(), br(),

      kinetic_view_ui("sod_", "smp_kinetic", what = "well"),

      br(),

      h3("Blank correction (plate of each sample)"),

      p(
        "Blank2 (without mercaptoethanol) is subtracted from every slope; ",
        "the corrected Blank1 slope (with mercaptoethanol) is the 100% ",
        "oxidation reference used to calculate the % inhibition of the samples."
      ),

      verbatimTextOutput("sod_smp_blank_text"),

      h3("Calculation parameters"),

      numericInput(
        "sod_standard_volume",
        "Volume of standard solution loaded in the wells (\u00b5L)",
        value = SOD_DEFAULT_STANDARD_VOLUME,
        min = 0, step = 1
      ),

      check_details(
        "Check the sample volumes and dilution factors (entered in tab 01. Plate Layout)",
        tableOutput("sod_sample_table_preview")
      ),

      actionButton(
        "sod_calculate_activity",
        "Calculate SOD activity",
        class = "btn-primary"
      ),

      br(), br(),

      verbatimTextOutput("sod_activity_info_text"),
      uiOutput("sod_range_warning"),

      h3("Technical replicate results"),

      div(
        class = "formula-box",
        h3("Status of each well"),
        tags$ul(
          tags$li(strong("OK: "), "% inhibition within the range of the standards used in the curve."),
          tags$li(
            strong("Outside calibration range: "),
            "% inhibition outside the range of the standards used (extrapolation). ",
            "Not used in the means unless the box below is checked; adjust the ",
            "dilution of the sample if possible."
          ),
          tags$li(
            strong("Invalid: "),
            "% inhibition <= 0% (the sample oxidizes NADH at least as fast as Blank1) or ",
            ">= 100%. No activity is calculated."
          )
        )
      ),

      p(
        strong(
          "Optional: you can remove some technical replicates before calculating ",
          "the mean SOD activity by selecting the corresponding rows and ",
          "then clicking the button \"Remove selected technical replicates\"."
        )
      ),

      DTOutput("sod_replicate_table"),
      br(),
      actionButton("sod_remove_replicates", "Remove selected technical replicates", class = "btn-remove"),
      actionButton("sod_undo_replicates", "Undo last removal", class = "btn-undo"),

      br(), br(),

      h3("Mean results"),

      checkboxInput(
        "sod_include_outside",
        "Include the wells outside the calibration range in the means (extrapolated values)",
        value = FALSE
      ),

      p(em(
        "N_wells: number of wells of the sample; N_used: number of wells used ",
        "in the mean; Wells not used: wells left out of the mean, and why."
      )),

      DTOutput("sod_mean_table"),

      uiOutput("sod_dilution_check_pointer")
    ),


    ## Tab 05 - Specific activity ---------------------------------------------

    tabPanel(
      "05. Specific Activity",
      br(),
      div(
        class = "formula-box",
        h3("Calculation of the specific activity:"),
        div(
          class = "formula",
          HTML("SOD specific activity = Mean SOD activity<sub>undiluted extract</sub> / [Proteins]")
        ),
        param_table(list(
          c("SOD specific activity", "U/mg protein", "Activity per mg of protein."),
          c("Mean SOD activity<sub>undiluted extract</sub>", "U/mL", "Mean of the technical replicates (tab 04. Enzyme Activity)."),
          c("[Proteins]", "mg/mL", "Protein concentration of the undiluted extract.")
        )),
        p(
          "[Proteins] are matched to each sample by its SampleID. They must ",
          "be those of the undiluted extract, as calculated by the ",
          "Proteins module."
        )
      ),
      protein_source_ui("sod_"),
      actionButton(
        "sod_calculate_specific_activity",
        "Calculate specific activity",
        class = "btn-primary"
      ),
      br(), br(),
      uiOutput("sod_specific_activity_message"),
      br(),
      DTOutput("sod_specific_activity_table")
    ),


    ## Tab 06 - Export --------------------------------------------------------

    tabPanel(
      "06. Export",

      br(),

      h2("Export results"),

      p("Select the analysis stages that you want to include in the Excel workbook."),

      checkboxGroupInput(
        "sod_export_sheets",
        "Sheets to export",
        choices = c(
          "Plate Layout(s)" = "plate_smp",
          "Sample Table (volumes and dilution factors)" = "dilution",
          "Clean Data - Calibration" = "clean_cal",
          "Clean Data - All Wells" = "clean_smp",
          "Linear Regression - Calibration" = "reg_cal",
          "Calibration Curve (parameters)" = "cal_params",
          "Calibration Curve (figure)" = "cal_figure",
          "Calibration Wells" = "cal_points",
          "Linear Regression - Samples" = "reg_smp",
          "Technical Replicate Results" = "replicate",
          "Mean Results" = "mean",
          "Dilution Linearity Check" = "dil_check",
          "Specific Activity" = "specific",
          "Analysis Parameters" = "parameters"
        ),
        selected = c("cal_params", "cal_figure", "replicate", "mean", "specific", "parameters")
      ),

      downloadButton(
        "sod_download_results",
        "Download selected results"
      )
    )
  )
)
