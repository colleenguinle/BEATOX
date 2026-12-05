# Example mode =============================================================
# beatox_example() opens the application with the fictitious example
# dataset already loaded in every module: plate layouts (validated),
# sample tables (dilution factors and volumes) and plate reader files
# (imported), and the data table of the Statistical models module.
# The calculation steps are left to the user.
#
# The example files were simulated from known true values (sheet "True
# values (simulation)" of the example layouts file); the module
# settings below describe them.

EXAMPLE_SCENARIO <- paste0(
  "To evaluate the effects of trifluoroacetic acid (TFA) on marine organisms, ",
  "blue mussels (Mytilus edulis) were exposed for 28 days to three experimental ",
  "treatments under controlled laboratory conditions: Low TFA (1 \u00b5g/L), ",
  "High TFA (100 \u00b5g/L), and a Control. Each treatment group comprised three ",
  "replicate tanks of eight mussels (n = 24 per condition). Biochemical assays ",
  "were conducted on the cytosolic fraction of digestive gland extracts, with each ",
  "sample analyzed in triplicate wells across three assay plates."
)

EXAMPLE_N_PLATES <- 3L
plate_files <- function(prefix) paste0(prefix, "_plate", seq_len(EXAMPLE_N_PLATES), ".xlsx")
plate_sheets <- function(prefix) paste0(prefix, " plate ", seq_len(EXAMPLE_N_PLATES))

EXAMPLE_SETTINGS <- list(
  proteins = list(
    dilution = "1",
    cal_layout = "Proteins - calibration",
    cal_file = "Proteins_calibration.xlsx",
    smp_layouts = plate_sheets("Proteins - samples"),
    smp_files = plate_files("Proteins_samples")
  ),
  AChE = list(
    volume = 5, dilution = "1",
    smp_layouts = plate_sheets("AChE -"),
    smp_files = plate_files("AChE_kinetics")
  ),
  GST = list(
    volume = 10, dilution = "1",
    smp_layouts = plate_sheets("GST -"),
    smp_files = plate_files("GST_kinetics")
  ),
  sod = list(
    volume = 10, dilution = "1/16", standard_volume = 10,
    cal_layout = "SOD - calibration",
    cal_file = "SOD_calibration_kinetics.xlsx",
    smp_layouts = plate_sheets("SOD - samples"),
    smp_files = plate_files("SOD_samples_kinetics")
  ),
  looh = list(
    volume = 5, dilution = "1", standard_volume = 5,
    cal_layout = "LOOH - calibration",
    cal_before = "LOOH_calibration_before_FeII.xlsx",
    cal_after = "LOOH_calibration_after_FeII.xlsx",
    smp_layouts = plate_sheets("LOOH - samples"),
    smp_before = plate_files("LOOH_samples_before_FeII"),
    smp_after = plate_files("LOOH_samples_after_FeII")
  ),
  catalase = list(
    volume = 5,
    file = "Catalase_kinetics_all_samples.xlsx"
  ),
  stats_file = "Statistics_example.csv",
  # units of the variables of the example table (default
  # Y-axis titles of the graphs)
  stats_units = c(
    "Proteins" = "mg/mL",
    "CAT" = "U/mg proteins",
    "SOD" = "U/mg proteins",
    "GST" = "nmol GS-DNB/min/mg proteins",
    "AChE" = "nmol ASCh/min/mg proteins",
    "LOOH" = "nmol TBH/mg proteins"
  ),
  layouts_file = "Plate_layouts_example.xlsx"
)


# Plate layout (wide format, as in the plate tables) of an example sheet.
example_layout <- function(sheet) {
  df <- as.data.frame(
    readxl::read_excel(
      beatox_example_file(EXAMPLE_SETTINGS$layouts_file),
      sheet = sheet, col_types = "text"
    ),
    stringsAsFactors = FALSE
  )
  df[is.na(df)] <- ""
  out <- create_plate()
  out[, PLATE_COLUMNS] <- df[, PLATE_COLUMNS]
  out
}

# Sample table of the example for a module (ids: SampleIDs of the plates).
example_sample_table <- function(ids, dilution, volume = NULL) {
  df <- data.frame(SampleID = ids, Dilution_factor = as.character(dilution), stringsAsFactors = FALSE)
  if (!is.null(volume)) df$Sample_volume_uL <- volume
  df
}

# Small information box shown in tab 02 of a module in example mode.
example_files_note <- function(files) {
  div(
    class = "example-note",
    strong("Example mode: "),
    "the example files below are already imported. Go on to the next tab ",
    "(the 'Import' button is only needed to import your own files).",
    tags$ul(lapply(files, function(f) tags$li(code(f))))
  )
}


#' Open the application with the example dataset
#'
#' Opens BEATOX with a fictitious example dataset already loaded in
#' every module. The dataset simulates a 28-day laboratory exposure of
#' blue mussels (*Mytilus edulis*) to trifluoroacetic acid (TFA) at two
#' concentrations (1 and 100 µg/L) and a control, with three tanks of
#' eight mussels per condition. In each plate module (Proteins, AChE,
#' GST, SOD, LOOH), the three samples plates and the calibration plate are
#' entered and validated, the dilution factors and volumes are filled in
#' and the plate reader files are imported: the calculation steps are
#' left to the user. The Statistical models module is loaded with the
#' table obtained by processing these plates with the application.
#'
#' The example data include, on purpose, a few abnormal values that show
#' how they are handled (well outside the calibration range, air bubble,
#' pipetting omission, abnormally high individual value). They are described
#' in the `README_example_data.txt` file of the example folder
#' (`dirname(beatox_example_file("README_example_data.txt"))`).
#'
#' @param ... Arguments passed to [run_app()], e.g., `launch.browser`.
#'
#' @return Called for its side effect (runs the application).
#'
#' @seealso [beatox_example_file()] for the paths of the example files.
#' @examples
#' if (interactive()) {
#'   beatox_example()
#' }
#' @export
beatox_example <- function(...) {
  run_app(example = TRUE, ...)
}


#' Paths to the example data files
#'
#' Gives the path of the files of the example dataset (fictitious
#' microplate reader exports, plate layouts and statistical data table),
#' e.g., to import them into the application or to read them in R.
#'
#' @param file Name of an example file. If `NULL` (default), the names
#'   of all the example files are returned.
#'
#' @return The full path to the example file, or a character vector
#'   with the names of all the example files.
#'
#' @examples
#' beatox_example_file()
#' beatox_example_file("Statistics_example.csv")
#' @export
beatox_example_file <- function(file = NULL) {
  dir <- system.file("extdata", package = "BEATOX")
  if (is.null(file)) {
    return(sort(list.files(dir)))
  }
  path <- file.path(dir, file)
  if (!file.exists(path)) {
    stop(
      "Unknown example file '", file, "'. Available files: ",
      paste(list.files(dir), collapse = ", "),
      call. = FALSE
    )
  }
  path
}


# Sample table of the example for a module, from the SampleIDs of its
# example plate layouts.
example_initial_table <- function(sheets, ids_fun, dilution, volume = NULL) {
  ids <- unique(unlist(lapply(sheets, function(s) ids_fun(plate_to_long(example_layout(s))))))
  example_sample_table(ids, dilution, volume)
}


# Banner shown at the top of every page in example mode.
example_banner_ui <- function() {
  div(
    class = "example-banner",
    span(class = "example-badge", "Example dataset"),
    "In every module, the plate layouts, the sample tables and the files are ",
    "already loaded: start each module at the tab after 'Data Import'. ",
    "To analyze your own data, click ", strong("Leave example data"),
    " in the sidebar."
  )
}

# Description of the example dataset (Introduction tab, example mode).
example_intro_ui <- function() {
  div(
    class = "example-intro",
    h3("Example dataset"),
    p(strong(
      "Disclaimer: The dataset displayed here is simulated for demonstration ",
      "purposes to showcase each step of the application."
    )),
    h4("Experimental design"),
    p(HTML(paste0(
      "To evaluate the effects of trifluoroacetic acid (TFA) on marine organisms, blue mussels ",
      "(<em>Mytilus edulis</em>) were exposed for 28 days to three experimental treatments under ",
      "controlled laboratory conditions: Low TFA (1 \u00b5g/L), High TFA (100 \u00b5g/L), and a ",
      "Control. Each treatment group comprised three replicate tanks of eight mussels ",
      "(n = 24 per condition). Biochemical assays were conducted on the cytosolic fraction of ",
      "digestive gland extracts, with each sample analyzed in triplicate wells across three ",
      "assay plates."
    ))),
    p(
      "Each biochemical assay uses three plates of samples (in the Proteins, SOD and LOOH ",
      "modules, they follow the plate of standards, plate 1): the first holds tanks T1 (Control), ",
      "T4 (Low TFA) and T7 (High TFA); the second holds tanks T2 (Control), T5 (Low TFA) and ",
      "T8 (High TFA); the third holds tanks T3 (Control), T6 (Low TFA) and T9 (High TFA), so ",
      "that no condition is confounded with a plate. Each plate has its own Blank wells. ",
      "Samples are named T<tank>-I<individual> (e.g., T5-I3); their condition is given in ",
      "the data table of the Statistical models module."
    ),
    h4("How to use the example"),
    tags$ol(
      tags$li("In each module, tabs 01 (plate layouts, dilution factors and volumes) and 02 (data import) are already completed: check them, then go through the following tabs (calibration curve, regressions, activities or concentrations)."),
      tags$li("Use the Proteins module first and choose 'Use the results of the Proteins module of this session' to calculate the specific activities and LOOH concentrations."),
      tags$li("The Statistical models module is loaded with the table obtained by processing these plates with the application (one row per mussel).")
    ),
    h4("Abnormal values included on purpose"),
    p("A few abnormal values were included, to show how they are handled:"),
    tags$ul(
      tags$li(strong("Proteins: "), "a well with a double deposit of extract, above the calibration range (excluded from the mean by default)."),
      tags$li(strong("AChE: "), "a well with an air bubble (erratic kinetics), flagged by the R\u00b2 threshold, to be removed in the regression table."),
      tags$li(strong("GST: "), "a well in which the extract was not dispensed (slope close to the Blank wells): visible in the technical replicate results, to be removed."),
      tags$li(strong("LOOH: "), "an extract (T5-I3) with an abnormally high value, flagged as a potential outlier in the Statistical models module.")
    )
  )
}


#' Templates of the generic import formats
#'
#' Gives the path of the template files of the generic formats accepted by
#' the import steps of the application, for the exports of any plate
#' reader:
#' * `Template_kinetic_generic.xlsx`: kinetic readings (AChE, GST and SOD
#'   modules): a time column whose header starts with "Time" ("Time (s)",
#'   "Time (min)"; values in seconds unless the header says "min", or
#'   "h:mm:ss") and one column per well, named after the well ("A01" or
#'   "A1").
#' * `Template_endpoint_plate.xlsx`: end-point readings (Proteins and LOOH
#'   modules): a plate matrix, with the column numbers 1 to 12 in the first
#'   row and the row letters A to H in the first column. A table with one
#'   column per well ("A01" or "A1") and one row of values is accepted as
#'   well.
#' * `Template_kinetic_cuvette.xlsx`: spectrophotometer kinetics (CAT
#'   activity module): a time column ("Time/s") and one absorbance column
#'   per cuvette, the unique names of the measurements in the row above
#'   ("Blank 1", "Blank 2" for the cuvettes without extract; the volume of
#'   extract can be written in the name, e.g., "Sample-3 10UL").
#'
#' The templates are .xlsx files; the import accepts .csv, .txt, .xlsx and .xls files.
#'
#' @param file Name of a template file. If `NULL` (default), the names of
#'   all the template files are returned.
#' @return The full path to the template file, or the names of the
#'   template files.
#' @examples
#' beatox_template_file()
#' readxl::read_excel(beatox_template_file("Template_kinetic_generic.xlsx"))[1:3, 1:5]
#' @export
beatox_template_file <- function(file = NULL) {
  dir <- system.file("templates", package = "BEATOX")
  if (is.null(file)) return(sort(list.files(dir)))
  path <- file.path(dir, file)
  if (!file.exists(path)) {
    stop("Unknown template file '", file, "'. Available files: ",
         paste(list.files(dir), collapse = ", "), call. = FALSE)
  }
  path
}


# Unit of a variable of the example table (NULL for any other
# file): default Y-axis title of the graphs of the statistical modules.
example_unit <- function(file_name, variable) {
  if (is.null(file_name) || !identical(basename(file_name), EXAMPLE_SETTINGS$stats_file)) return(NULL)
  u <- EXAMPLE_SETTINGS$stats_units[variable]
  if (length(u) == 0 || is.na(u)) NULL else unname(u)
}
