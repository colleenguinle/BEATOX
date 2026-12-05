# BEATOX

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/colleenguinle/BEATOX/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/colleenguinle/BEATOX/actions/workflows/R-CMD-check.yaml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
<!-- badges: end -->

**BEATOX** (Biochemical Endpoint Analysis toolkit for ecoTOXicology) is an R
package and Shiny application for the analysis of the biochemical assays
commonly used in ecotoxicology, from the raw exports of microplate readers
and spectrophotometers to the statistical comparison of experimental groups.
No programming skills are needed.

* **Six assays**: quantification of proteins and lipid hydroperoxides (LOOH),
  and activities of catalase (CAT), superoxide dismutase (SOD), glutathione
  S-transferase (GST) and acetylcholinesterase (AChE).
* **Statistics**: univariate tests, generalized linear (mixed) models and
  multivariate analyses (PCA, correlations, heatmap, PERMANOVA, IBR-T and IBR
  indices).
* **Traceable**: removed wells and values are recorded and can be restored,
  every step is exported to Excel, and an R script reproduces the analysis.
* **Offline**: the application runs locally, and the data never leave the
  computer.

<!-- Screenshot of the application (to add: man/figures/README-app.png)
![BEATOX with the example dataset loaded.](man/figures/README-app.png)
-->

## Installation

BEATOX requires R (≥ 4.1); RStudio is recommended. Install it once by
pasting these lines in the R console:

```r
install.packages("remotes")
remotes::install_github("colleenguinle/BEATOX", dependencies = TRUE, build_vignettes = TRUE)
```

The packages BEATOX depends on are installed automatically. If a graph fails
with `no applicable method for '@'`, run `install.packages("S7")` and restart R.

## Example

```r
BEATOX::beatox_example()
```

The application opens in the web browser with a simulated dataset loaded in
every module (exposure of blue mussels to trifluoroacetic acid): run the
calculation steps to discover each module.

## Run the app for your own data

```r
BEATOX::run_app()
```

## Import your own data

* **Assay modules**: the Excel or text exports of the plate reader (end-point
  or kinetic readings) or of the spectrophotometer (CAT activity). The
  exports of the Thermo Scientific Varioskan LUX are read directly; for other
  instruments, use the templates that can be downloaded from the Home page of
  the application.
* **Statistical modules**: one table (.csv, .txt, .xlsx or .xls) with one row
  per individual and the columns `Sample`, `Group` (or `Groupe`, `Condition` or `Site`), `Tank`
  (optional) and one column per variable.

## Workflow

![Workflow of BEATOX: raw data, assay modules, data table, statistics and outputs.](man/figures/README-workflow.png)

The modules are independent: the statistical modules can be used on their own
with any data table (one row per individual, one column per variable).

## Documentation

* `vignette("getting-started", package = "BEATOX")`: guided tour of the
  application with the example dataset.
* `vignette("statistical-strategy", package = "BEATOX")`: choices and
  justification of the statistical analyses.
* `vignette("modules-and-formats", package = "BEATOX")`: methods of each
  module, input formats, units, example data and validation.
* `vignette("adding-a-module", package = "BEATOX")`: adding a new assay to the
  application.

## Citation

```r
citation("BEATOX")
```

## About

Developed by Colleen Guinle (ORCID
[0009-0004-5287-6087](https://orcid.org/0009-0004-5287-6087)), ISOMer
laboratory, Nantes Université, France. License GPL (≥ 3), copyright Nantes
Université.

Questions, bug reports and suggestions: open an
[issue](https://github.com/colleenguinle/BEATOX/issues) (a free GitHub
account is needed). See [CONTRIBUTING.md](CONTRIBUTING.md) to propose a change.
