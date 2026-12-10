# Templates of the generic import formats

Gives the path of the template files of the generic formats accepted by
the import steps of the application, for the exports of any plate
reader:

- `Template_kinetic_generic.xlsx`: kinetic readings (AChE, GST and SOD
  modules): a time column whose header starts with "Time" ("Time (s)",
  "Time (min)"; values in seconds unless the header says "min", or
  "h:mm:ss") and one column per well, named after the well ("A01" or
  "A1").

- `Template_endpoint_plate.xlsx`: end-point readings (Proteins and LOOH
  modules): a plate matrix, with the column numbers 1 to 12 in the first
  row and the row letters A to H in the first column. A table with one
  column per well ("A01" or "A1") and one row of values is accepted as
  well.

- `Template_kinetic_cuvette.xlsx`: spectrophotometer kinetics (CAT
  activity module): a time column ("Time/s") and one absorbance column
  per cuvette, the unique names of the measurements in the row above
  ("Blank 1", "Blank 2" for the cuvettes without extract; the volume of
  extract can be written in the name, e.g., "Sample-3 10UL").

## Usage

``` r
beatox_template_file(file = NULL)
```

## Arguments

- file:

  Name of a template file. If `NULL` (default), the names of all the
  template files are returned.

## Value

The full path to the template file, or the names of the template files.

## Details

The templates are .xlsx files; the import accepts .csv, .txt, .xlsx and
.xls files.

## Examples

``` r
beatox_template_file()
#> [1] "Template_endpoint_plate.xlsx"  "Template_kinetic_cuvette.xlsx"
#> [3] "Template_kinetic_generic.xlsx"
readxl::read_excel(beatox_template_file("Template_kinetic_generic.xlsx"))[1:3, 1:5]
#> # A tibble: 3 × 5
#>   `Time (min)`   A01   A02   A03   A04
#>          <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1            0 0.211 0.208 0.210 0.2  
#> 2            1 0.212 0.210 0.212 0.206
#> 3            2 0.214 0.211 0.213 0.210
```
