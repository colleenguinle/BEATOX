#' BEATOX: Biochemical Endpoint Analysis toolkit for Ecotoxicology
#'
#' BEATOX simplifies and automates the analysis of data from biochemical
#' assays commonly used in ecotoxicology (quantification of proteins and
#' lipid hydroperoxides; activities of catalase, superoxide dismutase,
#' glutathione S-transferase and acetylcholinesterase).
#'
#' @section Application:
#' [run_app()] opens the Shiny application; [beatox_example()] opens it with
#' a simulated example dataset loaded in every module (the "Load example
#' data" button of the sidebar does the same in a running application).
#' The application works offline once the package is installed.
#'
#' @section Analysis functions:
#' Each module of the application can also be run in an R script, from the
#' plate reader files to the final results. The "R code" module of the
#' application writes such a script for the analysis done in the
#' application.
#' * [beatox_plate()]: plate layout of a 96-well plate.
#' * [beatox_proteins()]: protein concentrations (Bradford assay).
#' * [beatox_catalase()]: catalase activity (spectrophotometer cuvettes).
#' * [beatox_sod()]: SOD activity.
#' * [beatox_gst()]: GST activity (enzyme kinetics).
#' * [beatox_ache()]: AChE activity (enzyme kinetics).
#' * [beatox_looh()]: lipid hydroperoxides (FOX assay).
#' * [beatox_stats()]: statistical comparison of experimental conditions
#'   (generalized linear mixed models, 'glmmTMB').
#' * [beatox_ibrt()], [ibrt_calculate()], [beatox_multivariate()]: IBR-T index (Catteau et al., 2023) and multivariate analyses.
#' * [beatox_example_file()]: paths of the example files.
#' * [beatox_module()], [beatox_modules()], [add_beatox_module()]: modules of
#'   the application (to add a module, see `vignette("adding-a-module")`).
#'
#' @keywords internal
#' @import shiny
#' @importFrom dplyr filter mutate select arrange group_by summarise
#'   left_join inner_join transmute rename bind_rows n n_distinct first
#'   coalesce case_when desc across all_of group_split pull
#' @importFrom rlang .data :=
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom stringr str_extract str_remove str_remove_all str_detect
#'   str_count fixed
#' @importFrom readxl excel_sheets read_excel
#' @importFrom openxlsx createWorkbook addWorksheet writeData
#'   setColWidths saveWorkbook
#' @importFrom DT DTOutput renderDT formatStyle styleEqual
#' @importFrom rhandsontable rhandsontable hot_col hot_table hot_to_r
#'   renderRHandsontable rHandsontableOutput
#' @importFrom stats lm coef sd median var setNames complete.cases
#' @importFrom graphics plot points abline legend par rect text segments
#'   arrows axis box mtext boxplot title polygon lines plot.new
#' @importFrom grDevices png dev.off adjustcolor
#' @importFrom utils head
"_PACKAGE"
