# LOOH concentrations (FOX assay)

Runs the complete calculation of the LOOH module: import of the readings
before and after Fe(II), TBH calibration curve(s), TBH equivalents of
the technical replicates, means per sample and, when protein
concentrations are given, LOOH per mg of protein.

## Usage

``` r
beatox_looh(
  files_before,
  files_after,
  layouts,
  sample_table,
  curve_for = NULL,
  standard_volume = LOOH_DEFAULT_LOADING_VOLUME,
  include_blank = TRUE,
  removed_calibration_wells = character(0),
  removed_wells = character(0),
  include_outside = FALSE,
  proteins = NULL
)
```

## Arguments

- files_before, files_after:

  Paths of the exports of each plate read before and after the addition
  of Fe(II) (one per plate, same order).

- layouts:

  List of plate layouts (see
  [`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md)),
  one per plate.

- sample_table:

  Data frame with `SampleID`, `Dilution_factor` and `Sample_volume_uL`.

- curve_for:

  With several plates of standards: number of the plate whose
  calibration curve is used for each plate (one value per plate).

- standard_volume:

  Volume of standard in the wells (µL).

- include_blank:

  Include the Blank wells as the 0 µM point.

- removed_calibration_wells:

  Calibration wells removed from the curve(s).

- removed_wells:

  Technical replicates removed before the means.

- include_outside:

  Include the wells outside the calibration range in the means.

- proteins:

  Protein concentrations (see
  [`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md)).

## Value

An object of class `beatox_looh` with the tables
`calibration_parameters`, `calibration_wells`, `replicates`, `means` and
`final` (or `NULL`), and the calibration curve(s) (`calibration`: list
named by plate).

## Details

Every plate may hold blanks, standards and samples, in any combination
(see
[`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md)):
each plate with standards gives a calibration curve; a plate without
standards uses the only curve, or the curve given in `curve_for`.
