# UI - AChE activity tab (Shiny module "ache") =============================
# Settings of the assay: ACHE_ASSAY (fct_ache.R).

ache_tab_ui <- function(example = FALSE) {

  cfg <- ACHE_ASSAY
  ns <- NS("ache")
  np <- ns("")

  tabPanel(
    "AChE activity",

    br(),

    h1("Acetylcholinesterase activity (AChE)"),

    p(
      span("Complete workflow for the determination of AChE activity (", .noWS = "after"),
      ref_link("Ellman et al., 1961", "ellman"), span(").", .noWS = "before")
    ),

    bs4Dash::tabsetPanel(

      ## Tab 01 - Plate layout + sample table -----------------------------------

      tabPanel(
        "01. Plate Layout",

        br(),

        layout_source_ui(np),

        div(
          class = "nomenclature-box",

          div(class = "nomenclature-title", "Plate nomenclature"),

          tags$ul(
            tags$li(
              strong("Blank: "), code("Blank"),
              " (at least one well, required for the blank correction)."
            ),
            tags$li(
              strong("Samples: "), "any name chosen by the user. ",
              "Use the same SampleIDs as in the protein file (or the Proteins ",
              "module), so that protein concentrations can be matched ",
              "automatically to calculate the specific activity (tab 04. Specific Activity)."
            ),
            tags$li(
              strong("Technical replicates: "),
              "replicate wells of the same sample must use the same SampleID."
            )
          )
        ),

        h2("Plate(s)"),

        samples_plates_ui(
          np, "plate_table", "validate_plate", "plate_status",
          help = "Enter or paste the Blank and sample names directly into the 96-well plate.",
          n = if (example) length(EXAMPLE_SETTINGS$AChE$smp_layouts) else 1,
          plate_label = "Plate"
        ),

        hr(),

        sample_table_ui(
          np,
          with_volume = TRUE,
          default_volume = cfg$sample_volume,
          volume_help = paste0(
            " It can differ between tissues (e.g., depending on the protein ",
            "concentration of the extract)."
          )
        )
      ),


      ## Tab 02 - Data import ---------------------------------------------------

      tabPanel(
        "02. Data Import",

        br(),

        h2("Data import and preprocessing"),

        p(
          "The AChE assay is based on a kinetic measurement. ",
          "Time values are converted automatically from seconds to minutes."
        ),

        if (example) example_files_note(EXAMPLE_SETTINGS$AChE$smp_files),

        samples_files_ui(np, "varioskan_file", "Upload the data file", plate_label = "plate"),

        actionButton(ns("import_data"), "Import and validate data", class = "btn-primary"),

        br(), br(),

        h3("Parameter verification"),
        tableOutput(ns("parameter_check")),

        h3("Import summary"),
        tableOutput(ns("import_summary")),

        h3("Well consistency check"),
        verbatimTextOutput(ns("well_check")),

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


      ## Tab 03 - Enzyme activity -----------------------------------------------
      # (linear regression, blank correction, activity)

      tabPanel(
        "03. Enzyme Activity",

        br(),

        h2("AChE activity"),

        div(
          class = "formula-box",
          h3("Principle of the assay"),
          p(
            "Acetylcholinesterase hydrolyzes acetylthiocholine; the thiocholine ",
            "produced reacts with DTNB and forms the yellow TNB anion, which can be ",
            "quantified at its absorption maximum, 412 nm (Ellman et al., 1961)."
          )
        ),

        div(
          class = "formula-box",

          h3("Calculation steps of the AChE activity"),

          calc_step(
            1, "Slope of each well",
            "Slope = \u0394Abs / \u0394t",
            extra = param_table(list(
              c("Slope", "a.u./min", "Slope of the linear regression of the absorbance against time, over the regression window (see below)."),
              c("\u0394Abs", "a.u.", "Change in absorbance of the well."),
              c("\u0394t", "min", "Time interval.")
            ))
          ),

          calc_step(
            2, "Blank correction",
            "Corrected slope = Slope<sub>sample</sub> \u2212 mean slope<sub>Blank</sub>",
            "The mean slope of the Blank wells is subtracted from the slope of ",
            "every sample well."
          ),

          calc_step(
            3, "Activity of the diluted extract",
            "Activity<sub>diluted extract</sub> = Corrected slope / (\u03b5 \u00d7 l) \u00d7 (V<sub>total</sub> / V<sub>sample</sub>) \u00d7 1000",
            "Beer-Lambert law: Corrected slope / (\u03b5 \u00d7 l) is the rate of product formation in the well ", "(mM/min = \u00b5mol/min/mL); \u00d7 1000 converts \u00b5mol into nmol.",
            extra = param_table(list(
              c("Activity<sub>diluted extract</sub>", "nmol ASCh/min/mL", "Activity of the (diluted) extract loaded in the well."),
              c("Corrected slope", "a.u./min", "Slope of the sample well minus the mean slope of the Blank wells (step 2)."),
              c("\u03b5", "mM\u207b\u00b9\u00b7cm\u207b\u00b9", "Molar extinction coefficient of TNB."),
              c("l", "cm", "Optical path length in the well."),
              c("V<sub>total</sub>", "\u00b5L", "Total reaction volume in the well."),
              c("V<sub>sample</sub>", "\u00b5L", "Volume of (diluted) extract in the well (table of tab 01. Plate Layout).")
            ))
          ),

          calc_step(
            4, "Activity of the undiluted extract",
            "AChE activity<sub>undiluted extract</sub> = Activity<sub>diluted extract</sub> \u00d7 Dilution factor",
            "Dilution factor of the extract before the assay (table of tab 01. Plate Layout; 1 = no dilution)."
          ),

          p(em(AU_NOTE))
        ),

        h3("Linear regression of each well"),

        regression_parameters_ui(
          np, cfg$window_start, cfg$window_end, what = "well"
        ),

        actionButton(ns("run_regression"), "Run linear regression", class = "btn-primary"),

        br(), br(),

        uiOutput(ns("r2_warning")),

        strong(
          "Optional: you can remove some wells that do not meet the R\u00b2 ",
          "threshold by selecting the corresponding rows and then clicking ",
          "the button \"Remove selected wells\"."
        ),

        br(), br(),

        DTOutput(ns("regression_table")),

        br(),

        actionButton(ns("remove_regression_wells"), "Remove selected wells", class = "btn-remove"),
        actionButton(ns("undo_regression_wells"), "Undo last removal", class = "btn-undo"),

        br(), br(),

        kinetic_view_ui(np, "kinetic", what = "well"),

        br(),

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
              HTML("Molar extinction coefficient \u03b5 (mM<sup>\u22121</sup>\u00b7cm<sup>\u22121</sup>)"),
              value = cfg$epsilon, min = 0, step = 0.1
            )
          ),
          column(
            4,
            numericInput(
              ns("total_volume"),
              "Total reaction volume in the well (\u00b5L)",
              value = cfg$total_volume, min = 0, step = 1
            )
          ),
          column(
            4,
            numericInput(
              ns("optical_path"),
              "Optical path length l (cm)",
              value = cfg$path, min = 0, step = 0.01
            )
          )
        ),

        p(
          em(
            "Default values from the laboratory protocol: \u03b5 = ", cfg$epsilon,
            " mM\u207b\u00b9\u00b7cm\u207b\u00b9 for TNB, total volume = ",
            cfg$total_volume, " \u00b5L, l = ", cfg$path, " cm. The optical path ",
            "of a microplate well depends on the volume in the well: adjust ",
            "it to your conditions. \u03b5 is the value of Ellman et al. (1961) at 412 nm, ",
            "the absorption maximum of TNB. If the plates are read at 405 nm (fixed filter ",
            "of some plate readers), the absorbance of TNB is slightly lower and the ",
            "activities are slightly underestimated with this \u03b5. Report the wavelength, ",
            "and do not mix data read at 405 and 412 nm in the same study."
          )
        ),

        check_details(
          "Check the sample volumes and dilution factors (entered in tab 01. Plate Layout)",
          tableOutput(ns("sample_table_preview"))
        ),

        actionButton(ns("calculate_activity"), "Calculate AChE activity", class = "btn-primary"),

        br(), br(),

        h3("Technical replicate results"),

        p(
          strong(
            "Optional: you can remove some technical replicates before ",
            "calculating the mean activity by selecting the corresponding rows ",
            "and then clicking the button \"Remove selected technical replicates\"."
          )
        ),

        uiOutput(ns("negative_warning")),
        DTOutput(ns("replicate_table")),

        br(),

        actionButton(ns("remove_replicates"), "Remove selected technical replicates", class = "btn-remove"),
        actionButton(ns("undo_replicates"), "Undo last removal", class = "btn-undo"),

        br(), br(),

        h3("Mean results"),

        p(em("N_wells: number of wells (technical replicates) used in the mean.")),
        DTOutput(ns("mean_table"))
      ),


      ## Tab 04 - Specific activity ---------------------------------------------

      tabPanel(
        "04. Specific Activity",

        br(),

        div(
          class = "formula-box",
          h3("Calculation of the specific activity:"),
          div(
            class = "formula",
            HTML("AChE specific activity = Mean AChE activity<sub>undiluted extract</sub> / [Proteins]")
          ),
          param_table(list(
            c("AChE specific activity", "nmol ASCh/min/mg protein", "Activity per mg of protein."),
            c("Mean AChE activity<sub>undiluted extract</sub>", "nmol ASCh/min/mL", "Mean of the technical replicates (tab 03. Enzyme Activity)."),
            c("[Proteins]", "mg/mL", "Protein concentration of the undiluted extract.")
          )),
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


      ## Tab 05 - Export --------------------------------------------------------

      tabPanel(
        "05. Export",

        br(),

        h2("Export results"),

        p("Select the analysis stages that you want to include in the Excel workbook."),

        checkboxGroupInput(
          ns("export_sheets"),
          "Sheets to export",
          choices = c(
            "Plate Layout" = "plate",
            "Sample Table (volumes and dilution factors)" = "sample_table",
            "Clean Data - Long Format" = "clean_long",
            "Clean Data - Wide Format" = "clean_wide",
            "Linear Regression" = "regression",
            "Blank Correction" = "blank",
            "Technical Replicate Results" = "replicate",
            "Mean Results" = "mean",
            "Specific Activity" = "specific",
            "Analysis Parameters" = "parameters"
          ),
          selected = c("replicate", "mean", "specific", "parameters")
        ),

        downloadButton(ns("download_results"), "Download selected results")
      )
    )
  )
}
