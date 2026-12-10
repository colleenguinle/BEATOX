# SOD activity

Runs the complete calculation of the SOD activity module: import of the
kinetic readings, slopes over a common regression window, blank
corrections (Blank1, Blank2), calibration curve(s) log10(SOD) vs %
inhibition, SOD activities of the technical replicates, means per
sample, dilution linearity check and, when protein concentrations are
given, specific activity.

## Usage

``` r
beatox_sod(
  files,
  layouts,
  sample_table,
  curve_for = NULL,
  window_start = SOD_DEFAULT_WINDOW_START,
  window_end = SOD_DEFAULT_WINDOW_END,
  removed_calibration_wells = character(0),
  inhibition_min = SOD_DEFAULT_INHIBITION_MIN,
  inhibition_max = SOD_DEFAULT_INHIBITION_MAX,
  removed_regression_wells = character(0),
  standard_volume = SOD_DEFAULT_STANDARD_VOLUME,
  removed_wells = character(0),
  include_outside = FALSE,
  proteins = NULL
)
```

## Arguments

- files:

  Paths of the kinetic exports (one per plate).

- layouts:

  List of plate layouts (see
  [`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md)),
  one per plate.

- sample_table:

  Data frame with `SampleID`, `Dilution_factor` and `Sample_volume_uL`.

- curve_for:

  With several plates of standards: number of the plate whose
  calibration curve is used for each plate (one value per plate).

- window_start, window_end:

  Regression window (min).

- removed_calibration_wells:

  Calibration wells (blanks and standards of the plates with standards)
  removed.

- inhibition_min, inhibition_max:

  Working range of the % inhibition.

- removed_regression_wells:

  Sample and blank wells removed after the regression.

- standard_volume:

  Volume of standard solution in the wells (µL).

- removed_wells:

  Technical replicates removed before the means.

- include_outside:

  Include the wells outside the calibration range in the means.

- proteins:

  Protein concentrations (see
  [`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md)).

## Value

An object of class `beatox_sod` with the tables
`calibration_parameters`, `calibration_wells`, `regression`,
`replicates`, `means`, `dilution_check` and `specific`, and the
calibration curve(s) (`calibration`: list named by plate).

## Details

Every plate may hold blanks, standards and samples, in any combination
(see
[`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md)):
each plate with standards gives a calibration curve; a plate without
standards uses the only curve, or the curve given in `curve_for`. Every
plate needs its own Blank1 and Blank2 wells.
