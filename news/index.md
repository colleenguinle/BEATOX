# Changelog

## BEATOX 1.0.0

First public release.

### Assay modules

- Proteins (Bradford, 1976), catalase (Claiborne, 1985), superoxide
  dismutase (Paoletti et al., 1986; microplate protocol of Noury, 2016),
  glutathione S-transferase (Habig et al., 1974), acetylcholinesterase
  (Ellman et al., 1961) and lipid hydroperoxides (FOX assay, Arab and
  Steghens, 2004).
- Plate layouts typed, pasted or painted on up to six 96-well plates
  (blanks, standards and samples in any combination, one calibration
  curve per plate of standards), or read from the data files.
- Import of the exports of the Thermo Scientific Varioskan LUX and of
  any plate reader through generic formats (.csv, .txt, .xlsx, .xls);
  catalase kinetics from spectrophotometer files.
- Calibration curves and kinetic regressions with blank corrections,
  quality flags (R² thresholds, values outside the calibration range,
  negative values), optional removal of wells with their reason and an
  undo history, means of the technical replicates and normalization to
  the protein concentrations.
- Excel export of every intermediate table, of the analysis parameters
  and of the version of BEATOX used.

### Statistical modules

- Univariate tests: normality of the residuals (Shapiro-Wilk),
  homogeneity of the variances (Brown-Forsythe Levene test), potential
  outliers (Tukey’s rule, never removed automatically; a value can be
  removed from the analysis of one variable only, with its reason, an
  undo history and the R code), global test (Student, Welch or
  Wilcoxon-Mann-Whitney for two groups; ANOVA, Welch ANOVA or
  Kruskal-Wallis otherwise) and pairwise comparisons (Tukey, Dunnett,
  Games-Howell or Dunn tests), with letters or stars on the graphs.
- Statistical models: generalized linear (mixed) models fitted with
  glmmTMB (Gamma distribution with log link by default, tank as random
  effect), choice of the distribution with randomized quantile
  residuals, Wald tests with the degrees of freedom of the experimental
  units, effect sizes, optional permutation test, potential outliers
  with documented removal and sensitivity analysis, and test of the
  inter-individual variability.
- Multivariate analyses: principal component analysis, correlation
  matrix and heatmap (horizontal or vertical) with hierarchical
  clustering, choice of the groups included in each analysis, PERMANOVA
  with PERMDISP, and integrated indices IBR-T (adapted from Catteau et
  al., 2023: variables selected by tests against the reference group of
  the study instead of thresholds; checked against the worked example of
  the article, Fig. 2) and IBR (Beliaeff and Burgeot, 2002; direction of
  the effect of each variable, checked against the worked example of the
  article, Table 3).
- The strategy of each statistical module is explained step by step in
  the application (tab “00. Statistical strategy”) and in
  [`vignette("statistical-strategy")`](https://colleenguinle.github.io/BEATOX/articles/statistical-strategy.md).

### Graphs

- ggplot2 graphs with one “Edit the graph” menu per graph (type of graph
  and values shown, layout, texts, colors, theme, axes, legend, cells
  and dendrograms of the matrices), downloads in PNG, TIFF, SVG or PDF,
  and a figure composer for multi-panel figures.

### Reproducibility and extension

- The R code module writes the R script that reproduces the analysis
  done in the application; every module has an analysis function that
  can be used in R scripts
  ([`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md),
  [`beatox_univariate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_univariate.md),
  [`beatox_stats()`](https://colleenguinle.github.io/BEATOX/reference/beatox_stats.md),
  [`beatox_multivariate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_multivariate.md)…).
- New assay modules can be added without modifying the existing ones
  ([`beatox_module()`](https://colleenguinle.github.io/BEATOX/reference/beatox_module.md),
  [`vignette("adding-a-module")`](https://colleenguinle.github.io/BEATOX/articles/adding-a-module.md)).
- Simulated example dataset
  ([`beatox_example()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example.md))
  and unit tests that check that the simulated true values are
  recovered.
- The application works offline once the package is installed.
