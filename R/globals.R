# Column names used with non-standard evaluation (dplyr, tidyr). They
# are declared here so that R CMD check does not report them as
# undefined global variables.
utils::globalVariables(c(
  # aesthetics of the ggplot2 graphs (columns of the data of each layer)
  "Group", "PC", "PCx", "PCy", "cum", "estimate", "fill", "label", "lower", "lx", "ly",
  "qx", "qy", "status", "time", "upper", "v", "x", "x1", "x2", "xend", "xj", "y", "yend",
  "hjust", "vjust", "Residual", "Fitted", "cos2", "k", "lev", "star", "ys", "yv",
  ".mean", ".sd", ".use", ".value", ".why", "[SOD] read on curve (U std/mL)",
  "% inhibition", "Abs_after_FeII", "Abs_before_FeII", "Absorbance",
  "Variable",
  "Column", "Concentration_mg_mL", "Concentration_U_mL", "Condition",
  "Corrected slope", "Corrected_Absorbance", "Corrected_Delta_Abs",
  "Corrected_Slope", "Delta_Abs", "Dilution factor", "Dilution factor used",
  "Dilution_factor", "Dilution_factor_value", "End_point", "Extract",
  "Group_1", "Group_2", "In_fit", "In_working_range", "Inhibition_pct",
  "Log10_concentration", "Mean protein concentration (mg/mL)",
  "Mean SOD activity (U/mL)", "Mean_Blank_Absorbance", "Mean_Blank_Delta_Abs",
  "Mean_inhibition_pct", "N", "N variables flagged",
  "N_used", "N_wells", "Protein concentration (mg/mL)",
  "Protein concentration read on curve (mg/mL)",
  "R2", "R2_OK", "Reading", "Reason", "Row", "Row_ID", "Sample",
  "Sample_volume_uL", "Sample_volume_value", "SampleID", "SD SOD activity (U/mL)",
  "Slope", "SOD activity - diluted extract (U/mL)", "SOD activity (U/mL)",
  "Start", "Start_point", "Start_min", "End_min", "Status", "Tank", "TBH_from_curve_uM",
  "TBH_tube_uM", "Time_min", "Type", "Value", "Volume_factor",
  "Well"
))
