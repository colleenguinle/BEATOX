# Open the application with the example dataset

Opens BEATOX with a fictitious example dataset already loaded in every
module. The dataset simulates a 28-day laboratory exposure of blue
mussels (*Mytilus edulis*) to trifluoroacetic acid (TFA) at two
concentrations (1 and 100 µg/L) and a control, with three tanks of eight
mussels per condition. In each plate module (Proteins, AChE, GST, SOD,
LOOH), the three samples plates and the calibration plate are entered
and validated, the dilution factors and volumes are filled in and the
plate reader files are imported: the calculation steps are left to the
user. The Statistical models module is loaded with the table obtained by
processing these plates with the application.

## Usage

``` r
beatox_example(...)
```

## Arguments

- ...:

  Arguments passed to
  [`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md),
  e.g., `launch.browser`.

## Value

Called for its side effect (runs the application).

## Details

The example data include, on purpose, a few abnormal values that show
how they are handled (well outside the calibration range, air bubble,
pipetting omission, abnormally high individual value). They are
described in the `README_example_data.txt` file of the example folder
(`dirname(beatox_example_file("README_example_data.txt"))`).

## See also

[`beatox_example_file()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example_file.md)
for the paths of the example files.

## Examples

``` r
if (interactive()) {
  beatox_example()
}
```
