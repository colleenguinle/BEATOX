# GST activity - settings and pipeline function =========================
# (Habig et al., 1974)
# Interface: ui_gst.R; server: server_gst.R; calculation
# functions shared with the other enzyme module: utils_enzymes.R.

# Default parameters of the assay (laboratory protocol). The molar
# extinction coefficient is expressed in mM-1 cm-1.
GST_ASSAY <- list(
  id = "gst",
  name = "GST",
  tab = "GST activity",
  reference = "Habig et al., 1974",
  ref_key = "habig",
  wavelength = 340,
  window_start = 2,    # kinetic reading of the protocol: 5 min, one
  window_end = 5,      # reading every 30 s; the first 2 minutes are excluded
  epsilon = 9.6,
  path = 0.5,
  total_volume = 198,
  activity_unit = "nmol GS-DNB/min/mL",              # unit of the activity
  specific_unit = "nmol GS-DNB/min/mg proteins",     # unit of the specific activity
  sample_volume = 20
)


#' GST activity (enzyme kinetics)
#'
#' Runs the complete calculation of the GST activity module (Habig et
#' al., 1974): import of the kinetic readings, linear regression of each
#' well over the regression window, blank correction, activity of the
#' technical replicates, means per sample and, when protein
#' concentrations are given, specific activity.
#'
#' @inheritParams beatox_ache
#' @return An object of class `beatox_gst` with the tables `regression`,
#'   `blank_correction`, `replicates`, `means` and `specific` (or `NULL`).
#' @seealso [beatox_ache()] for the AChE activity.
#' @export
beatox_gst <- function(files, layouts, sample_table,
                       r2_threshold = DEFAULT_R2_THRESHOLD,
                       min_points = MIN_REGRESSION_POINTS,
                       window_start = GST_ASSAY$window_start,
                       window_end = GST_ASSAY$window_end,
                       automatic = FALSE,
                       removed_regression_wells = character(0),
                       epsilon = GST_ASSAY$epsilon,
                       total_volume = GST_ASSAY$total_volume,
                       optical_path = GST_ASSAY$path,
                       removed_wells = character(0), proteins = NULL) {
  enzyme_pipeline(
    "GST", files = files, layouts = layouts, sample_table = sample_table,
    r2_threshold = r2_threshold, min_points = min_points,
    window_start = window_start, window_end = window_end, automatic = automatic,
    removed_regression_wells = removed_regression_wells, epsilon = epsilon,
    total_volume = total_volume, optical_path = optical_path,
    removed_wells = removed_wells, proteins = proteins
  )
}
