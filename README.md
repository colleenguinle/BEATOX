# BEATOX

<!-- badges: start -->
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![R-CMD-check](https://github.com/colleenguinle/BEATOX/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/colleenguinle/BEATOX/actions/workflows/R-CMD-check.yaml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![DOI](https://zenodo.org/badge/github/1484743988.svg)](https://doi.org/10.5281/zenodo.25087578)
<!-- badges: end -->

**BEATOX** (Biochemical Endpoint Analysis toolkit for ecoTOXicology) is an R
package and Shiny application for the analysis of biochemical assays
commonly used in ecotoxicology, from the raw exports of microplate readers
and spectrophotometers to the statistical comparison of experimental groups.
No programming is needed beyond installing the package.

* **Six assays**: quantification of proteins and lipid hydroperoxides (LOOH),
  and activities of catalase (CAT), superoxide dismutase (SOD), glutathione
  S-transferase (GST) and acetylcholinesterase (AChE).
* **Statistics**: univariate tests, generalized linear (mixed) models and
  multivariate analyses (principal component analysis [PCA], correlations,
  heatmap, permutational multivariate analysis of variance [PERMANOVA], and
  the integrated biomarker response indices IBR-T and IBR).
* **Traceable**: removed wells and values are recorded and can be restored,
  every step is exported to Excel, and an R script reproduces the analysis.
* **Offline**: the application runs locally, and the data never leave the
  computer.

![Workflow of BEATOX: input data, data processing, output data, then data visualization and statistical analyses.](man/figures/README-workflow.png)

The modules are independent: the statistical modules can be used on their own
with any data table (one row per individual, one column per variable).

Although developed for ecotoxicology, BEATOX can be used in any field where
these assays are measured, such as ecophysiology or stress ecology, and its
statistical modules accept any data table.

## Installation

BEATOX requires R (≥ 4.1); RStudio is recommended. Install BEATOX once by
pasting these lines into the R console:

```r
install.packages("remotes")
remotes::install_github("colleenguinle/BEATOX", dependencies = TRUE, build_vignettes = TRUE)
```

BEATOX's dependencies are installed automatically. If a graph fails
with `no applicable method for '@'`, run `install.packages("S7")` and restart R.

## Example

```r
BEATOX::beatox_example()
```

The application opens in the web browser with a simulated dataset loaded in
every module (exposure of blue mussels to trifluoroacetic acid). Run the
calculation steps to explore each module.

## Run the app with your own data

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

## Tutorial

This walkthrough uses the example dataset (`BEATOX::beatox_example()`). All
the assay modules follow the same steps; the screenshots show the LOOH
assay.

### 1. Fill in the plate layout

In the assay module (here **LOOH**), in tab **01. Plate Layout**, type or
paste the name of each well into the 96-well plate: `Blank`, the standards
(`Std` followed by their concentration, e.g., `Std800`) and the sample
names. The technical replicates of a sample share the same name. With the
**Brush**, choose a name and click on a well, or drag over several wells, to
fill them. If the plate layout is already in the data files, choose the
option to skip this step.

<p align="center"><img src="man/figures/README-layout.png" width="85%" alt="Plate layout of the LOOH assay, filled with the brush tool."></p>

### 2. Import the raw data

In tab **02. Data Import**, upload the plate reader exports (for the
LOOH assay, the readings before and after the addition of Fe(II)) and click
**Import and validate data**. The exports of the Thermo Scientific Varioskan
LUX are read directly; for other instruments, use the templates that can be
downloaded from the Home page.

### 3. Check the calibration curve

In tab **03. Calibration Curve**, click **Calculate calibration curve**. The
equation and the R² are shown on the graph; filled points are the standards
used in the regression. To remove an aberrant standard, right-click on its
point (or select it and click **Remove selected wells**). Every removed well
is recorded and can be restored.

<p align="center"><img src="man/figures/README-calibration.png" width="85%" alt="TBH calibration curve of the LOOH assay."></p>

### 4. Calculate the concentrations or activities

The next tabs convert the absorbances of the samples into TBH (tert-butyl
hydroperoxide) equivalents, then into LOOH concentrations per mg protein, using the protein concentrations
calculated in the **Proteins** module. For the enzyme activities (CAT, SOD,
GST, AChE), the slope of each well is calculated from the kinetic
measurements. At each step, the variability of the technical replicates is
shown and aberrant replicates can be removed. The **Export** tab saves every
step in one Excel file.

### 5. Compare the groups

The statistical modules use a data table with one row per individual and the
columns `Sample`, `Group`, `Tank` (optional) and one column per variable.
Two modules compare the groups:

* **Univariate tests** follows the conventional approach. In tab
  **02. Statistical tests**, choose a variable. The test (ANOVA, Welch ANOVA
  or Kruskal-Wallis, then post hoc tests) is chosen based on the normality of
  the residuals and the homogeneity of the variances. The summary gives the test,
  its effect size and the significant pairwise comparisons. On the graph, two
  groups sharing a letter are not significantly different. These tests treat
  each individual as independent.
* **Statistical models** fits generalized linear (mixed) models. When
  individuals were kept in several tanks per group, the tank is the
  experimental unit: use this module, which includes the tank as a random
  effect (see the vignette *Statistical strategy of BEATOX*).

<table>
  <tr>
    <td width="55%"><img src="man/figures/README-stats.png" alt="Summary of a Kruskal-Wallis test in the Univariate tests module."></td>
    <td width="45%"><img src="man/figures/README-stats-graph.png" alt="Boxplot of LOOH by group with the letters of the pairwise comparisons."></td>
  </tr>
</table>

### 6. Integrate the biomarkers

**Multivariate analyses** includes the PCA, the correlations, the heatmap, the
PERMANOVA and the integrated biomarker response indices. In tab **06. IBR-T index**,
choose the reference group and click **Calculate the index**: each variable
that differs significantly from the reference is integrated into the
IBR-T (filled points on the star plot). BEATOX adapts the IBR-T of Catteau
et al. (2023): variables are selected by statistical tests instead of
thresholds.

<table>
  <tr>
    <td width="55%"><img src="man/figures/README-ibrt.png" alt="Settings of the IBR-T index in the Multivariate analyses module."></td>
    <td width="45%"><img src="man/figures/README-ibrt-graph.png" alt="Star plot of the IBR-T index of each group."></td>
  </tr>
</table>

### 7. Export and reproduce

Each module exports its results and parameters to Excel, the **Figure
composer** assembles several graphs into one figure, and the **R code** page
gives a script that reproduces the analysis in R.

## Documentation

* `vignette("getting-started", package = "BEATOX")`: guided tour of the
  application with the example dataset.
* `vignette("statistical-strategy", package = "BEATOX")`: the statistical
  choices and their justification.
* `vignette("modules-and-formats", package = "BEATOX")`: methods of each
  module, input formats, units, example data and validation.
* `vignette("adding-a-module", package = "BEATOX")`: adding a new assay to the
  application.

## Citation

Guinle C (2026). BEATOX: Biochemical Endpoint Analysis toolkit for Ecotoxicology.
R package version 1.0.0. <https://doi.org/10.5281/zenodo.25087578>

In R:

```r
citation("BEATOX")
```

## About

Developed by Colleen Guinle (ORCID
[0009-0004-5287-6087](https://orcid.org/0009-0004-5287-6087)), ISOMer
laboratory, Nantes Université, France. License GPL (≥ 3).

Questions, bug reports and suggestions: open an
[issue](https://github.com/colleenguinle/BEATOX/issues) (a free GitHub
account is needed). See [CONTRIBUTING.md](CONTRIBUTING.md) to propose a change.
