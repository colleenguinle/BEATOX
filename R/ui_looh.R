# UI - LOOH concentration tab content ======================================

looh_principle_ui <- function() div(
  class = "formula-box",

  h3("Principle of the assay"),

  p(
    "Lipid hydroperoxides (LOOH) oxidize Fe", tags$sup("2+"), " into Fe",
    tags$sup("3+"), " in acidic medium. Fe", tags$sup("3+"), " forms a ",
    "purple complex with xylenol orange (XO), with an absorption maximum at about ",
    span("560\u2013580 nm (", .noWS = "after"), ref_link("Arab and Steghens, 2004", "arab"), span(": 570 nm, with ", .noWS = "before"),
    "700 nm as the reference wavelength). In tissue extracts, the maximum can shift to ",
    "longer wavelengths (because of phospholipids). The module was developed with readings at ",
    "620 nm (protocol optimized for mussel digestive gland). The results are expressed ",
    "in equivalents of tert-butyl hydroperoxide (TBH) from the calibration curve, so no extinction coefficient is ",
    "needed and any wavelength of the complex can be used, provided that the TBH ",
    "standards and the samples are read at the same wavelength. Keep this wavelength for the whole study."
  ),

  tags$ul(
    tags$li(
      strong("Two readings per plate: "),
      "a first reading after the addition of xylenol orange and of the ",
      span("sample / standard / buffer (", .noWS = "after"), em("before Fe(II)"), span("), and a second ", .noWS = "before"),
      span("reading 30 min after the addition of the Fe(II) solution (", .noWS = "after"),
      em("after Fe(II)"), span(").", .noWS = "before")
    ),
    tags$li(
      strong("\u0394Abs = Abs after Fe(II) \u2212 Abs before Fe(II): "),
      "calculated for every well, it removes the absorbance of the sample ",
      "itself."
    )
  )
)


looh_tab_ui <- function(example = FALSE) tabPanel(
  "LOOH",

  br(),

  h1("Lipid hydroperoxides (LOOH)"),

  p(
    span("Complete workflow for the determination of LOOH concentrations (", .noWS = "after"),
    ref_link("Arab and Steghens, 2004", "arab"), span(").", .noWS = "before")
  ),

  bs4Dash::tabsetPanel(

    ## Tab 01 - Plate layouts + sample volumes --------------------------------

    tabPanel(
      "01. Plate Layout",

      br(),

      layout_source_ui("looh_"),


      div(
        class = "nomenclature-box",

        div(class = "nomenclature-title", "Plate nomenclature"),

        tags$ul(
          tags$li(
            strong("Blank: "), code("Blank")
          ),
          tags$li(
            strong("Standards: "), code("Std"),
            " followed by the TBH concentration ", strong("in the tubes"),
            " (\u00b5M): ",
            code("Std800"), span(", ", .noWS = "before"), code("Std400"), span(", ", .noWS = "before"),
            code("Std200"), span(", ", .noWS = "before"), code("Std100"), span(", ", .noWS = "before"), code("Std50"), span(", ", .noWS = "before"),
            code("Std25"), span(", ", .noWS = "before"), code("Std12.5"), span(", ", .noWS = "before"), code("Std6.25")
          ),
          tags$li(strong("Samples: "), "any name chosen by the user. ",
          "Use the same SampleIDs as in the protein file (or the Proteins module), so that ",
          "protein concentrations can be matched automatically to calculate the LOOH concentration per mg of protein (tab 05. LOOH Concentration)."),
          tags$li(
            strong("Technical replicates: "),
            "replicate wells of the same sample must use the same SampleID."
          )
        )
      ),

      h2("Plate(s)"),

      samples_plates_ui(
        "looh_", "plate_smp_table", "validate_plate_smp", "plate_smp_status",
        help = "Enter or paste the Blank, Std and sample identifiers directly into the 96-well plate.",
        n = if (example) 1 + length(EXAMPLE_SETTINGS$looh$smp_layouts) else 1,
        brush_labels = c("Blank", "Std800", "Std400", "Std200", "Std100", "Std50", "Std25", "Std12.5", "Std6.25"),
        plate_label = "Plate",
        intro = p(em(
          "All the technical replicates of a sample must be on the same plate. With ",
          "several plates, the wells are named 'P<plate>-<well>' (e.g., P2-A01) in ",
          "the result tables."
        ))
      ),

      hr(),

      h2("Volume of standard and volume factor"),

      p(
        "The calibration curve converts an absorbance into a TBH ",
        "concentration for the volume of standard loaded in the wells. A ",
        "sample loaded with a different volume brings proportionally more ",
        "or less LOOH to the well, so its result is multiplied by:"
      ),

      div(
        class = "formula",
        HTML("Volume factor = V<sub>standard</sub> / V<sub>sample</sub>")
      ),

      p(
        "Example: digestive gland with [Proteins] > 3.5 g/L loaded at ",
        "2.5 \u00b5L (+ 2.5 \u00b5L phosphate buffer) with standards loaded at 5 \u00b5L: ",
        "volume factor = 5 / 2.5 = 2."
      ),

      fluidRow(
        column(
          4,
          numericInput(
            "looh_standard_volume",
            "Volume of standard in the wells (\u00b5L)",
            value = LOOH_DEFAULT_LOADING_VOLUME,
            min = 0,
            step = 0.5
          )
        )
      ),

      sample_table_ui(
        "looh_",
        with_volume = TRUE,
        default_volume = LOOH_DEFAULT_LOADING_VOLUME,
        volume_help = " Change it for samples loaded at a volume different from that of the standards."
      ),

      uiOutput("looh_volume_factor_message")
    ),


    ## Tab 02 - Data import ---------------------------------------------------

    tabPanel(
      "02. Data Import",

      br(),

      h2("Data import and preprocessing"),

      p(
        "The LOOH assay is an end-point measurement read twice: before and ",
        "after the addition of Fe(II)."
      ),

      if (example) example_files_note(with(EXAMPLE_SETTINGS$looh, c(cal_before, cal_after, smp_before, smp_after))),

      fluidRow(
        column(6, samples_files_ui("looh_", "smp_before_file", "Data file - BEFORE Fe(II)", plate_label = "plate", narrow = FALSE)),
        column(6, samples_files_ui("looh_", "smp_after_file", "Data file - AFTER Fe(II)", layout_note = FALSE, plate_label = "plate", narrow = FALSE))
      ),

      actionButton(
        "looh_import_data",
        "Import and validate data",
        class = "btn-primary"
      ),

      br(), br(),

      h3("Import summary"),
      tableOutput("looh_import_summary"),

      h3("Well consistency check"),
      verbatimTextOutput("looh_well_check"),

      bs4Dash::tabsetPanel(
        tabPanel(
          "Calibration wells - long format", br(),
          downloadButton("looh_download_cal_long", "Download long format"),
          br(), br(),
          DTOutput("looh_cal_long_table")
        ),
        tabPanel(
          "Calibration wells - wide format", br(),
          downloadButton("looh_download_cal_wide", "Download wide format"),
          br(), br(),
          DTOutput("looh_cal_wide_table")
        ),
        tabPanel(
          "All wells - long format", br(),
          downloadButton("looh_download_smp_long", "Download long format"),
          br(), br(),
          DTOutput("looh_smp_long_table")
        ),
        tabPanel(
          "All wells - wide format", br(),
          downloadButton("looh_download_smp_wide", "Download wide format"),
          br(), br(),
          DTOutput("looh_smp_wide_table")
        )
      )
    ),


    ## Tab 03 - Calibration curve ---------------------------------------------

    tabPanel(
      "03. Calibration Curve",

      br(),

      h2("TBH calibration curve"),

      looh_principle_ui(),

      div(
        class = "formula-box",

        h3("Calculation steps of the calibration curve"),

        calc_step(
          1, "\u0394Abs of each well",
          "\u0394Abs = Abs<sub>after Fe(II)</sub> \u2212 Abs<sub>before Fe(II)</sub>",
          "Removes the absorbance of the well before the reaction (sample, ",
          "xylenol orange)."
        ),

        calc_step(
          2, "Blank correction",
          "\u0394Abs<sub>corrected</sub> = \u0394Abs<sub>well</sub> \u2212 mean \u0394Abs<sub>Blank</sub>",
          "Mean \u0394Abs of the Blank wells of the plate of the curve. The curve is ",
          "expressed in blank-corrected \u0394Abs. The samples are corrected ",
          "with the Blank wells of their own plate (tab 04. TBH Equivalents), so they are read on the ",
          "same scale even if the two plates have slightly different blanks. ",
          "When the Blank wells are included in the curve, their corrected ",
          "\u0394Abs (close to 0) form the 0 \u00b5M point."
        ),

        calc_step(
          3, "Calibration curve",
          "\u0394Abs<sub>corrected</sub> = a \u00d7 [TBH]<sub>tube</sub> + b",
          "Linear regression fitted on the individual wells of the standards ", "(and of the Blank wells as the 0 \u00b5M point if the box below is checked). ", "The protocol requires R\u00b2 \u2265 0.99; otherwise a new calibration curve must be prepared.",
          extra = param_table(list(
            c("\u0394Abs<sub>corrected</sub>", "a.u.", "Blank-corrected \u0394Abs of the well (step 2)."),
            c("[TBH]<sub>tube</sub>", "\u00b5M", "Concentration of the TBH standard in its tube."),
            c("a", "a.u./\u00b5M", "Slope of the calibration curve."),
            c("b", "a.u.", "Intercept of the calibration curve.")
          ))
        ),

        p(em(AU_NOTE))
      ),

      h3("Calibration parameters"),

      checkboxInput(
        "looh_include_blank",
        "Include Blank wells as the 0 \u00b5M point of the regression",
        value = TRUE
      ),

      div(class = "input-third", numericInput(
        "looh_r2_threshold",
        "R\u00b2 threshold",
        value = LOOH_DEFAULT_R2_THRESHOLD,
        min = 0,
        max = 1,
        step = 0.01
      )),

      p(em(R2_RULE_TEXT)),

      actionButton(
        "looh_calculate_calibration",
        "Calculate calibration curve",
        class = "btn-primary"
      ),

      br(), br(),

      uiOutput("looh_cal_curve_ui"),

      uiOutput("looh_cal_message"),

      h3("Regression parameters"),
      tableOutput("looh_cal_parameters"),

      h3("Calibration curve"),
      hover_plot_output("looh_cal_plot", height = "450px", menu = TRUE),
      br(),

      figure_download_ui("looh_cal_plot_dl"),

      br(), br(),

      h3("Calibration wells"),

      strong(
        "Optional: you can remove some calibration wells by selecting the ",
        "corresponding rows and then clicking the button ",
        "\"Remove selected wells\"."
      ),

      br(), br(),

      DTOutput("looh_cal_table"),

      br(),

      actionButton(
        "looh_remove_cal_points",
        "Remove selected wells",
        class = "btn-remove"
      ),
      actionButton(
        "looh_undo_cal_points",
        "Undo last removal",
        class = "btn-undo"
      )
    ),


    ## Tab 04 - Tbh equivalents of the samples --------------------------------

    tabPanel(
      "04. TBH Equivalents",

      br(),

      h2("TBH equivalents of the samples"),

      div(
        class = "formula-box",

        h3("Calculation steps of the TBH equivalents"),

        calc_step(
          1, "\u0394Abs and blank correction",
          "\u0394Abs<sub>corrected</sub> = \u0394Abs<sub>sample</sub> \u2212 mean \u0394Abs<sub>Blank</sub>",
          "\u0394Abs = Abs after Fe(II) \u2212 Abs before Fe(II) of the sample well; mean ",
          "\u0394Abs of the Blank wells of the plate (or of the plate of its ",
          "calibration curve if the plate has no Blank well)."
        ),

        calc_step(
          2, "Concentration read on the calibration curve",
          "[TBH]<sub>read</sub> = (\u0394Abs<sub>corrected</sub> \u2212 b) / a",
          "The wells read outside the range of the standards are flagged.",
          extra = param_table(list(
            c("[TBH]<sub>read</sub>", "\u00b5M", "TBH concentration read on the calibration curve."),
            c("\u0394Abs<sub>corrected</sub>", "a.u.", "Blank-corrected \u0394Abs of the sample well (step 1)."),
            c("a", "a.u./\u00b5M", "Slope of the calibration curve (tab 03. Calibration Curve)."),
            c("b", "a.u.", "Intercept of the calibration curve (tab 03. Calibration Curve).")
          ))
        ),

        calc_step(
          3, "LOOH concentration expressed as TBH equivalents",
          "LOOH<sub>TBH eq</sub> = [TBH]<sub>read</sub> \u00d7 (V<sub>standard</sub> / V<sub>sample</sub>) \u00d7 Dilution factor",
          "V", tags$sub("standard"), " / V", tags$sub("sample"), " corrects for a sample loaded with a ", "volume different from the standards (= 1 when the volumes are the same).",
          extra = param_table(list(
            c("LOOH<sub>TBH eq</sub>", "\u00b5M", "LOOH concentration of the extract, expressed as TBH equivalents."),
            c("[TBH]<sub>read</sub>", "\u00b5M", "TBH concentration read on the calibration curve (step 2)."),
            c("V<sub>standard</sub>", "\u00b5L", "Volume of standard loaded in the well."),
            c("V<sub>sample</sub>", "\u00b5L", "Volume of sample loaded in the well (tab 01. Plate Layout)."),
            c("Dilution factor", "-", "Dilution factor of the extract before the assay (tab 01. Plate Layout; 1 = no dilution).")
          ))
        ),

        p(em(AU_NOTE))
      ),

      h3("Calculation parameters"),

      check_details(
        "Check the sample volumes and dilution factors (entered in tab 01. Plate Layout)",
        tableOutput("looh_sample_table_preview")
      ),

      actionButton(
        "looh_calculate_tbh",
        "Calculate TBH equivalents",
        class = "btn-primary"
      ),

      br(), br(),

      verbatimTextOutput("looh_tbh_info_text"),
      uiOutput("looh_range_warning"),

      h3("Technical replicate results"),

      range_status_box_ui("TBH concentration read on the curve (before the volume correction)"),

      p(
        strong(
          "Optional: you can remove some technical replicates before calculating ",
          "the mean by selecting the corresponding rows and then clicking ",
          "the button \"Remove selected technical replicates\"."
        )
      ),

      uiOutput("looh_negative_warning"),
      DTOutput("looh_replicate_table"),

      br(),

      actionButton(
        "looh_remove_replicates",
        "Remove selected technical replicates",
        class = "btn-remove"
      ),
      actionButton(
        "looh_undo_replicates",
        "Undo last removal",
        class = "btn-undo"
      ),

      br(), br(),

      h3("Mean results"),

      checkboxInput(
        "looh_include_outside",
        "Include the wells outside the calibration range in the means (extrapolated values)",
        value = FALSE
      ),

      p(em(MEAN_COLUMNS_TEXT)),

      DTOutput("looh_mean_table")
    ),


    ## Tab 05 - Looh concentration (per mg of protein) -----------------------

    tabPanel(
      "05. LOOH Concentration",

      br(),

      div(
        class = "formula-box",

        h3("Calculation steps of the LOOH concentration"),

        calc_step(
          1, "LOOH concentration expressed as \u00b5mol per mg of protein",
          "LOOH<sub>\u00b5mol</sub> = LOOH<sub>TBH eq</sub> / ([Proteins] \u00d7 10<sup>3</sup>)",
          "[Proteins] is multiplied by 10", tags$sup("3"), " to obtain mg/L.",
          extra = param_table(list(
            c("LOOH<sub>\u00b5mol</sub>", "\u00b5mol TBH/mg protein", "LOOH concentration per mg of protein."),
            c("LOOH<sub>TBH eq</sub>", "\u00b5M (\u00b5mol/L of extract)", "Mean LOOH concentration of the sample, expressed as TBH equivalents (tab 04. TBH Equivalents)."),
            c("[Proteins]", "mg/mL (= g/L)", "Protein concentration of the pure extract.")
          ))
        ),

        calc_step(
          2, "Conversion into nmol per mg of protein",
          "LOOH<sub>nmol</sub> = LOOH<sub>\u00b5mol</sub> \u00d7 10<sup>3</sup>"
        ),

        p(
          "[Proteins] are matched to each sample by its SampleID. They must ",
          "be those of the pure (undiluted) extract, as calculated by the ",
          "Proteins module."
        )
      ),

      protein_source_ui("looh_"),

      actionButton(
        "looh_calculate_final",
        "Calculate LOOH concentrations",
        class = "btn-primary"
      ),

      br(), br(),

      uiOutput("looh_final_message"),

      br(),

      DTOutput("looh_final_table")
    ),


    ## Tab 06 - Export --------------------------------------------------------

    tabPanel(
      "06. Export",

      br(),

      h2("Export results"),

      p(
        "Select the analysis stages that you want to include ",
        "in the Excel workbook."
      ),

      checkboxGroupInput(
        "looh_export_sheets",
        "Sheets to export",

        choices = c(
          "Plate Layout(s)" = "plate_smp",
          "Sample Table (volumes and dilution factors)" = "volumes",
          "Clean Data - Calibration" = "clean_cal",
          "Clean Data - All Wells" = "clean_smp",
          "Calibration Curve (parameters)" = "cal_params",
          "Calibration Curve (figure)" = "cal_figure",
          "Calibration Wells" = "cal_points",
          "Technical Replicate Results (TBH equivalents)" = "replicate",
          "Mean Results (TBH equivalents)" = "mean",
          "LOOH Concentrations" = "final",
          "Analysis Parameters" = "parameters"
        ),

        selected = c(
          "cal_params",
          "cal_figure",
          "replicate",
          "mean",
          "final"
        )
      ),

      downloadButton(
        "looh_download_results",
        "Download selected results"
      )
    )
  )
)
