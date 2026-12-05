# AChE activity - settings and pipeline function ========================
# (Ellman et al., 1961)
# Interface: ui_ache.R; server: server_ache.R; calculation
# functions shared with the other enzyme module: utils_enzymes.R.

# Default parameters of the assay (laboratory protocol). The molar
# extinction coefficient is expressed in mM-1 cm-1.
ACHE_ASSAY <- list(
  id = "ache",
  name = "AChE",
  tab = "AChE activity",
  reference = "Ellman et al., 1961",
  ref_key = "ellman",
  wavelength = 405,
  window_start = 2,    # kinetic reading of the protocol: 15 min, one
  window_end = 15,     # reading per minute; the first 2 minutes are excluded
  epsilon = 13.6,
  path = 0.8,
  total_volume = 300,
  activity_unit = "nmol ASCh/min/mL",              # unit of the activity
  specific_unit = "nmol ASCh/min/mg proteins",     # unit of the specific activity
  sample_volume = 5
)


#' AChE activity (enzyme kinetics)
#'
#' Runs the complete calculation of the AChE activity module (Ellman et
#' al., 1961): import of the kinetic readings, linear regression of each
#' well over the regression window, blank correction, activity of the
#' technical replicates, means per sample and, when protein
#' concentrations are given, specific activity.
#'
#' @param files Paths of the kinetic exports of the sample plates.
#' @param layouts List of plate layouts of the sample plates.
#' @param sample_table Data frame with the columns `SampleID`,
#'   `Dilution_factor` and `Sample_volume_uL`.
#' @param r2_threshold R² threshold used to flag the well regressions.
#' @param min_points Minimum number of kinetic points of a regression.
#' @param window_start,window_end Regression window (min).
#' @param automatic Select automatically, for each well, the most linear
#'   part of the window (highest R², longest region when several are
#'   equivalent).
#' @param removed_regression_wells Wells removed after the regression.
#' @param epsilon Molar extinction coefficient (mM-1 cm-1).
#' @param total_volume Total reaction volume in the well (µL).
#' @param optical_path Optical path length (cm).
#' @param removed_wells Technical replicates removed before the means.
#' @param proteins Protein concentrations for the specific activity: result
#'   of [beatox_proteins()], data frame or path of a protein file (`NULL`:
#'   no specific activity).
#'
#' @return An object of class `beatox_ache` with the tables `regression`,
#'   `blank_correction`, `replicates`, `means` and `specific` (or `NULL`).
#' @seealso [beatox_gst()] for the GST activity.
#' @export
beatox_ache <- function(files, layouts, sample_table,
                        r2_threshold = DEFAULT_R2_THRESHOLD,
                        min_points = MIN_REGRESSION_POINTS,
                        window_start = ACHE_ASSAY$window_start,
                        window_end = ACHE_ASSAY$window_end,
                        automatic = FALSE,
                        removed_regression_wells = character(0),
                        epsilon = ACHE_ASSAY$epsilon,
                        total_volume = ACHE_ASSAY$total_volume,
                        optical_path = ACHE_ASSAY$path,
                        removed_wells = character(0), proteins = NULL) {
  enzyme_pipeline(
    "AChE", files = files, layouts = layouts, sample_table = sample_table,
    r2_threshold = r2_threshold, min_points = min_points,
    window_start = window_start, window_end = window_end, automatic = automatic,
    removed_regression_wells = removed_regression_wells, epsilon = epsilon,
    total_volume = total_volume, optical_path = optical_path,
    removed_wells = removed_wells, proteins = proteins
  )
}
