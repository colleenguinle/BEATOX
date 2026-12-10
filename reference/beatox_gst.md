# GST activity (enzyme kinetics)

Runs the complete calculation of the GST activity module (Habig et al.,
1974): import of the kinetic readings, linear regression of each well
over the regression window, blank correction, activity of the technical
replicates, means per sample and, when protein concentrations are given,
specific activity.

## Usage

``` r
beatox_gst(
  files,
  layouts,
  sample_table,
  r2_threshold = DEFAULT_R2_THRESHOLD,
  min_points = MIN_REGRESSION_POINTS,
  window_start = GST_ASSAY$window_start,
  window_end = GST_ASSAY$window_end,
  automatic = FALSE,
  removed_regression_wells = character(0),
  epsilon = GST_ASSAY$epsilon,
  total_volume = GST_ASSAY$total_volume,
  optical_path = GST_ASSAY$path,
  removed_wells = character(0),
  proteins = NULL
)
```

## Arguments

- files:

  Paths of the kinetic exports of the samples plates.

- layouts:

  List of plate layouts of the samples plates.

- sample_table:

  Data frame with the columns `SampleID`, `Dilution_factor` and
  `Sample_volume_uL`.

- r2_threshold:

  R² threshold used to flag the well regressions.

- min_points:

  Minimum number of kinetic points of a regression.

- window_start, window_end:

  Regression window (min).

- automatic:

  Select automatically, for each well, the most linear part of the
  window (highest R², longest region when several are equivalent).

- removed_regression_wells:

  Wells removed after the regression.

- epsilon:

  Molar extinction coefficient (mM-1 cm-1).

- total_volume:

  Total reaction volume in the well (µL).

- optical_path:

  Optical path length (cm).

- removed_wells:

  Technical replicates removed before the means.

- proteins:

  Protein concentrations for the specific activity: result of
  [`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md),
  data frame or path of a protein file (`NULL`: no specific activity).

## Value

An object of class `beatox_gst` with the tables `regression`,
`blank_correction`, `replicates`, `means` and `specific` (or `NULL`).

## See also

[`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md)
for the AChE activity.
