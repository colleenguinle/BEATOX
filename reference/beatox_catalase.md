# Catalase activity (spectrophotometer cuvettes)

Runs the complete calculation of the Catalase activity module: import of
the kinetics (one file per measurement, or one file with all the
measurements), linear regression of the initial part of each kinetic,
blank correction, rate of H2O2 decomposition, activity of each
measurement and of each sample (mean of the technical replicates) and,
when protein concentrations are given, specific activity.

## Usage

``` r
beatox_catalase(
  files = NULL,
  combined_file = NULL,
  sheet = NULL,
  measurement_table = NULL,
  sample_volume = CAT_DEFAULTS$sample_volume,
  total_volume = CAT_DEFAULTS$total_volume,
  window_start = CAT_DEFAULTS$window_start,
  window_end = CAT_DEFAULTS$window_end,
  automatic = FALSE,
  min_points = CAT_DEFAULTS$min_points,
  r2_threshold = DEFAULT_R2_THRESHOLD,
  removed_measurements = character(0),
  epsilon = CAT_DEFAULTS$epsilon,
  optical_path = CAT_DEFAULTS$path,
  removed_replicates = character(0),
  proteins = NULL
)
```

## Arguments

- files:

  Paths of the kinetic files, one file per measurement (the name of the
  file without its extension is the name of the measurement). Use
  `files` or `combined_file`.

- combined_file:

  Path of a single file with all the kinetics: a time column ("Time/s")
  and one absorbance column per measurement, the names of the
  measurements being in the row above the header.

- sheet:

  Sheet of `combined_file` (Excel file; default: the first).

- measurement_table:

  Data frame with the columns `Measurement`, `SampleID` (`"Blank"` for
  the blank), `Sample_volume_uL` and `Dilution_factor`. `NULL`
  (default): table built from the names of the measurements (volume of
  extract written in the name, e.g. `"C4 1-13 10UL"`, otherwise
  `sample_volume`).

- sample_volume:

  Volume of extract in the cuvette (µL), used when `measurement_table`
  is `NULL`.

- total_volume:

  Final volume in the cuvette (µL).

- window_start, window_end:

  Regression window (min).

- automatic:

  Select automatically the most linear part of the window (as for the
  AChE and GST modules).

- min_points:

  Minimum number of points of a regression.

- r2_threshold:

  R² threshold used to flag the regressions.

- removed_measurements:

  Measurements removed after the regression.

- epsilon:

  Molar extinction coefficient of H2O2 at 240 nm (M-1 cm-1).

- optical_path:

  Optical path of the cuvette (cm).

- removed_replicates:

  Measurements removed before the means.

- proteins:

  Protein concentrations for the specific activity (see
  [`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md);
  `NULL`: no specific activity).

## Value

An object of class `beatox_catalase` with the tables
`measurement_table`, `regression`, `blank_correction`, `replicates`,
`means` and `specific` (or `NULL`), and the imported kinetics (`data`).

## Examples

``` r
res <- beatox_catalase(
  combined_file = beatox_example_file("Catalase_kinetics_all_samples.xlsx"),
  automatic = TRUE
)
head(res$means)
#>   SampleID Sample volume (µL) Dilution factor N_measurements
#> 1    T1-I1                  5               1              1
#> 2    T1-I2                  5               1              1
#> 3    T1-I3                  5               1              1
#> 4    T1-I4                  5               1              1
#> 5    T1-I5                  5               1              1
#> 6    T1-I6                  5               1              1
#>   Mean CAT activity (U/mL) SD CAT activity (U/mL)
#> 1                 373.4928                     NA
#> 2                 411.4351                     NA
#> 3                 265.2359                     NA
#> 4                 298.7221                     NA
#> 5                 308.8290                     NA
#> 6                 275.7864                     NA
```
