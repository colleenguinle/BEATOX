# BEATOX: Biochemical Endpoint Analysis Toolkit for Ecotoxicology

BEATOX simplifies and automates the analysis of data from biochemical
assays commonly used in ecotoxicology (quantification of proteins and
lipid hydroperoxides; activities of catalase, superoxide dismutase,
glutathione S-transferase and acetylcholinesterase).

## Application

[`run_app()`](https://colleenguinle.github.io/BEATOX/reference/run_app.md)
opens the Shiny application;
[`beatox_example()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example.md)
opens it with a simulated example dataset loaded in every module (the
"Load example data" button of the sidebar does the same in a running
application). The application works offline once the package is
installed.

## Analysis functions

Each module of the application can also be run in an R script, from the
plate reader files to the final results. The "R code" module of the
application writes such a script for the analysis done in the
application.

- [`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md):
  plate layout of a 96-well plate.

- [`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md):
  protein concentrations (Bradford assay).

- [`beatox_catalase()`](https://colleenguinle.github.io/BEATOX/reference/beatox_catalase.md):
  catalase activity (spectrophotometer cuvettes).

- [`beatox_sod()`](https://colleenguinle.github.io/BEATOX/reference/beatox_sod.md):
  SOD activity.

- [`beatox_gst()`](https://colleenguinle.github.io/BEATOX/reference/beatox_gst.md):
  GST activity (enzyme kinetics).

- [`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md):
  AChE activity (enzyme kinetics).

- [`beatox_looh()`](https://colleenguinle.github.io/BEATOX/reference/beatox_looh.md):
  lipid hydroperoxides (FOX assay).

- [`beatox_stats()`](https://colleenguinle.github.io/BEATOX/reference/beatox_stats.md):
  statistical comparison of experimental conditions (generalized linear
  mixed models, 'glmmTMB').

- [`beatox_ibrt()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ibrt.md),
  [`ibrt_calculate()`](https://colleenguinle.github.io/BEATOX/reference/ibrt_calculate.md):
  IBR-T index (Catteau et al., 2023).

- [`beatox_example_file()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example_file.md):
  paths of the example files.

- [`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md),
  [`beatox_modules()`](https://colleenguinle.github.io/BEATOX/reference/beatox_modules.md),
  [`add_beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/add_beatox_module.md):
  modules of the application (to add a module, see
  [`vignette("adding-a-module")`](https://colleenguinle.github.io/BEATOX/articles/adding-a-module.md)).

## See also

Useful links:

- <https://github.com/colleenguinle/BEATOX>

- Report bugs at <https://github.com/colleenguinle/BEATOX/issues>

## Author

**Maintainer**: Colleen Guinle
<364498661+colleenguinle@users.noreply.github.com>
([ORCID](https://orcid.org/0009-0004-5287-6087)) (ISOMer laboratory,
Nantes Université, France)
