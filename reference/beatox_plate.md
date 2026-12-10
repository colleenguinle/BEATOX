# Plate layout of a 96-well plate

Builds a plate layout (one row per plate row A-H, one column per plate
column 01-12) from the content of the eight rows of the plate. Empty
wells are written `""` or `NA`.

## Usage

``` r
beatox_plate(
  A = NULL,
  B = NULL,
  C = NULL,
  D = NULL,
  E = NULL,
  F = NULL,
  G = NULL,
  H = NULL
)
```

## Arguments

- A, B, C, D, E, F, G, H:

  Character vectors of length 12: content (SampleID, `"Blank"`,
  `"Std..."`) of the wells of each row, from column 1 to 12.

## Value

A data frame in the format of the plate layout tables of the
application.

## Examples

``` r
layout <- beatox_plate(A = c("Blank", "Blank", "Blank", rep("", 9)))
```
