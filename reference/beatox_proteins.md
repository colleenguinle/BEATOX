# Protein concentrations (Bradford assay)

Runs the complete calculation of the Proteins module: import of the
end-point readings, BSA calibration curve(s), protein concentrations of
the technical replicates (each plate corrected with its own Blank wells)
and means per sample.

## Usage

``` r
beatox_proteins(
  files,
  layouts,
  sample_table,
  curve_for = NULL,
  include_blank = FALSE,
  removed_calibration_wells = character(0),
  removed_wells = character(0),
  include_outside = FALSE
)
```

## Arguments

- files:

  Paths of the plate reader exports (one per plate).

- layouts:

  List of plate layouts (see
  [`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md)),
  one per plate.

- sample_table:

  Data frame with the columns `SampleID` and `Dilution_factor`.

- curve_for:

  With several plates of standards: number of the plate whose
  calibration curve is used for each plate (vector with one value per
  plate; the values of the plates with standards are ignored). `NULL`
  when there is a single plate of standards.

- include_blank:

  Include the Blank wells as the 0 mg/mL point (not recommended: the
  Bradford standard curve is not linear below the lowest standard).

- removed_calibration_wells:

  Calibration wells removed from the curve(s) (named
  "P\<plate\>-\<well\>" when there are several plates).

- removed_wells:

  Technical replicates (wells) removed before the means.

- include_outside:

  Include the wells outside the calibration range in the means.

## Value

An object of class `beatox_proteins` with the tables
`calibration_parameters`, `calibration_wells`, `replicates`, `means` and
`proteins` (format used for the normalization of the other modules), and
the fitted curve(s) (`calibration`: list named by the plate of each
curve).

## Details

Every plate may hold blanks, standards and samples: standards and
samples on the same plate, a plate of standards and one or several
plates of samples, or several plates of standards (analyses on several
days). Each plate with standards gives a calibration curve (its blanks
and standards); the samples of a plate are calculated with the curve of
their own plate, or, for a plate without standards, with the only curve
or the curve given in `curve_for`.
