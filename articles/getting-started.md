# Getting started with BEATOX

BEATOX processes the raw data of the biochemical assays used in
ecotoxicology, from the export of the plate reader (or
spectrophotometer) to the comparison of the experimental conditions and
an integrated index (IBR-T, Integrative Biomarker Response – Threshold).
This tutorial follows the example dataset of the package through the
application, then shows the same analysis in an R script.

## 1. Installation and start

``` r

# from GitHub
remotes::install_github("colleenguinle/BEATOX", dependencies = TRUE, build_vignettes = TRUE)
# or from a package file (offline computer)
install.packages("BEATOX_1.0.0.tar.gz", repos = NULL)

library(BEATOX)
run_app()          # your own data
beatox_example()   # the example dataset already loaded in every module
```

Restart R after installing a new version, so that the new version is
used.

## 2. The example dataset

The example simulates a 28-day exposure of blue mussels (*Mytilus
edulis*) to trifluoroacetic acid (TFA) in three conditions: Control, Low
TFA (1 µg/L) and High TFA (100 µg/L), with three tanks of eight mussels
per condition. The data are fictitious: they were simulated from known
values (sheet “True values (simulation)” of the example layouts file). A
few anomalies were added on purpose (a well outside the calibration
range, an air bubble in a well, a well without extract, a cuvette mixed
too late, an initial absorbance out of range, a sample measured with two
volumes, an abnormally high value). They are described in the file
`README_example_data.txt`:

``` r

library(BEATOX)
head(beatox_example_file())
#> [1] "AChE_kinetics_plate1.xlsx"          "AChE_kinetics_plate2.xlsx"         
#> [3] "AChE_kinetics_plate3.xlsx"          "Catalase_kinetics_all_samples.xlsx"
#> [5] "GST_kinetics_plate1.xlsx"           "GST_kinetics_plate2.xlsx"
```

![Home page of the application in example mode.](figures/home.png)

Home page of the application in example mode.

## 3. A plate module: Proteins

Every plate module (Proteins, superoxide dismutase \[SOD\], glutathione
S-transferase \[GST\], acetylcholinesterase \[AChE\], lipid
hydroperoxides \[LOOH\]) follows similar steps (the names and numbers of
the tabs vary between assays):

1.  **Plate Layout**: the names of the wells are typed or pasted on
    96-well plates (`Blank`, standards `Std<concentration>`, samples),
    or painted with the brush (choose a name, then click or drag over
    the wells). The dilution factor (and volume) of each sample is also
    entered. This step can be skipped when the data files contain the
    plate layout: the `Layout definitions` sheet of the Varioskan
    exports (filled in the instrument software, or edited in Excel after
    the measurement), or a sheet named `Layout` for other plate readers.
2.  **Data Import**: the export of the plate reader (.csv, .txt, .xlsx
    or .xls). The exports of the Thermo Scientific Varioskan LUX are
    read directly; for other readers, use the generic templates
    available on the Home page
    ([`beatox_template_file()`](https://colleenguinle.github.io/BEATOX/reference/beatox_template_file.md)).
3.  **Calibration curve or kinetic regressions**, with blank
    corrections, an R² alert and, for the kinetics, a plot of each well
    with the points used in the regression.
4.  **Results per technical replicate**, optional removal of a well
    (with an undo history), and means per sample.
5.  **Normalization to the protein concentration** (specific activity;
    not in the Proteins module), using the protein concentrations from
    the Proteins module of the same session or from a protein file.
6.  **Export** of an Excel workbook with every intermediate table and
    the parameters used (those that differ from the default values are
    flagged).

![Calibration curve of the Proteins
module.](figures/proteins_calibration.png)

Calibration curve of the Proteins module.

## 4. The CAT activity module

Catalase is measured in spectrophotometer cuvettes, one sample at a
time: the data are either one kinetic-run file per measurement or one
file with all the measurements. A measurement table gives the SampleID
(`Blank` for the blank), the volume of extract and the dilution factor
of each measurement. The absorbance at the start of the kinetic run
should be between 0.8 and 1.0; measurements outside this range are
flagged.

![Regression of each measurement in the CAT activity
module.](figures/catalase_kinetic.png)

Regression of each measurement in the CAT activity module.

## 5. Comparison of groups: Univariate tests and Statistical models

The data table has one row per individual, with the columns `Sample`,
`Group` (or `Groupe`, `Condition` or `Site`), `Tank` (optional) and one
column per variable (any numeric data). Two modules compare the groups
for each variable:

- **Univariate tests**: the conventional approach. The test is chosen
  based on the normality of the residuals (Shapiro-Wilk) and the
  homogeneity of the variances (Levene): t-test, ANOVA or Welch ANOVA
  when the residuals are normal, Wilcoxon-Mann-Whitney or Kruskal-Wallis
  test otherwise, followed by Tukey, Dunnett, Games-Howell or Dunn
  tests.
- **Statistical models**: one generalized linear (mixed) model per
  variable (tank as random effect, Gamma distribution by default), with
  effect sizes and a test of the inter-individual variability.

The tab “00. Statistical strategy” of each module explains its choices;
the vignette
[`vignette("statistical-strategy")`](https://colleenguinle.github.io/BEATOX/articles/statistical-strategy.md)
details the strategy of the Statistical models module and when to use
each module. When individuals are kept in tanks, the tank is the
experimental unit: use the Statistical models module.

![Comparison of the groups: mean estimated by the model, 95% confidence
interval and individual values.](figures/stats_comparison.png)

Comparison of the groups: mean estimated by the model, 95% confidence
interval and individual values.

## 6. Multivariate analyses

The Multivariate analyses module explores several variables measured on
the same individuals: principal component analysis, correlation matrix
and heatmap with hierarchical clustering, PERMANOVA (permutational
multivariate analysis of variance) with PERMDISP (test of multivariate
dispersion). It also integrates the variables into one index per group.
With a reference group, it uses an adaptation of the IBR-T index
(Catteau et al., 2023), which integrates the variables that differ
significantly from the reference group (instead of using thresholds).
Without a reference group, it uses the original IBR (Beliaeff and
Burgeot, 2002).

![Star plot of the IBR-T index (Multivariate analyses
module).](figures/ibrt.png)

Star plot of the IBR-T index (Multivariate analyses module).

## 7. The R code of the analysis

The **R code** module writes the R script that reproduces the analysis
done in the application: files, plate layouts, sample tables,
parameters, and removed wells and values. Keep it with your data: it
documents every step.

![R script generated by the R code module.](figures/rcode.png)

R script generated by the R code module.

## 8. The same analysis in an R script

Each module has an analysis function. For example, the following code
calculates the catalase activity and runs the statistical analysis of
the example dataset:

``` r

cat_res <- beatox_catalase(
  combined_file = beatox_example_file("Catalase_kinetics_all_samples.xlsx"),
  removed_measurements = "T5-I2"
)
head(cat_res$means)
#>   SampleID Sample volume (µL) Dilution factor N_measurements
#> 1    T1-I1                  5               1              1
#> 2    T1-I2                  5               1              1
#> 3    T1-I3                  5               1              1
#> 4    T1-I4                  5               1              1
#> 5    T1-I5                  5               1              1
#> 6    T1-I6                  5               1              1
#>   Mean CAT activity (U/mL) SD CAT activity (U/mL)
#> 1                 344.1123                     NA
#> 2                 461.1604                     NA
#> 3                 278.7831                     NA
#> 4                 291.1836                     NA
#> 5                 321.5798                     NA
#> 6                 276.6660                     NA
```

``` r

stats <- beatox_stats(beatox_example_file("Statistics_example.csv"), reference = "Control")
stats$summary
ibrt <- beatox_ibrt(stats)
ibrt$ibrt
```

The other functions are
[`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md),
[`beatox_sod()`](https://colleenguinle.github.io/BEATOX/reference/beatox_sod.md),
[`beatox_gst()`](https://colleenguinle.github.io/BEATOX/reference/beatox_gst.md),
[`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md)
and
[`beatox_looh()`](https://colleenguinle.github.io/BEATOX/reference/beatox_looh.md),
and
[`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md)
writes plate layouts.

## 9. Preparing your own data

- Name the blank wells or measurements `Blank` (`Blank1` and `Blank2`
  for SOD) and use the same SampleIDs in every module, so that the
  protein concentrations are matched automatically.
- Technical replicates share the same SampleID (and, for catalase, the
  same volume of extract and dilution factor).
- Decide on the parameters of the analysis (regression windows,
  thresholds, volumes) and the criteria for removing a value before
  looking at the results, and apply them to all the samples.
