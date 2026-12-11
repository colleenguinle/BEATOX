# Modules, input formats and units

This vignette gathers the reference information on BEATOX: what each
module does, the formats of the files it imports, the units of the
results, the example dataset and the validation of the calculations. For
a guided tour of the application, see
[`vignette("getting-started", package = "BEATOX")`](https://colleenguinle.github.io/BEATOX/articles/getting-started.md).

## Modules

The modules are independent: each can be used on its own.

| Module | Method | Main outputs |
|----|----|----|
| **Proteins** | Bradford (1976), bovine serum albumin (BSA) calibration curve | Protein concentration of the undiluted extract (mg/mL) |
| **CAT activity** | Claiborne (1985), kinetic reading at 240 nm in cuvettes (one file per sample, or one file with all the samples) | Activity (U/mL) and specific activity (U/mg protein) |
| **SOD activity** | Paoletti et al. (1986), microplate protocol of Noury (2016) | Activity (U/mL) and specific activity (U/mg protein) |
| **GST activity** | Habig et al. (1974), kinetic reading at 340 nm | Activity (nmol GS-DNB/min/mL) and specific activity (nmol GS-DNB/min/mg protein) |
| **AChE activity** | Ellman et al. (1961), kinetic reading at 412 nm | Activity (nmol ASCh hydrolyzed/min/mL) and specific activity (nmol ASCh hydrolyzed/min/mg protein) |
| **LOOH** | FOX (ferrous oxidation–xylenol orange) assay, Arab and Steghens (2004), tert-butyl hydroperoxide (TBH) calibration curve | TBH equivalents (µM) and LOOH (nmol TBH/mg protein) |
| **Univariate tests** | Shapiro-Wilk (residuals), Levene (Brown-Forsythe), t-tests, ANOVA, Welch ANOVA or Kruskal-Wallis; Tukey, Dunnett, Games-Howell or Dunn post hoc tests | Comparison of groups, potential outliers, letters / stars on the graphs |
| **Statistical models** | Generalized linear (mixed) models, `glmmTMB` | Comparison of groups, effect sizes, inter-individual variability |
| **Multivariate analyses** | Principal component analysis (PCA), Spearman / Pearson correlations, heatmap with clustering, permutational multivariate analysis of variance (PERMANOVA) and test of multivariate dispersion (PERMDISP) (Anderson 2001, 2006), IBR-T (Catteau et al., 2023) or original IBR (Beliaeff and Burgeot, 2002) | Scores and correlation circle, correlation matrix, heatmap, tests, integrated indices and star plots |
| **R code** |  | R script that reproduces the analysis done in the application |
| **Bibliography** |  | References cited in the application |

Every plate module follows similar steps (the names and numbers of the
tabs vary between assays). Plate layouts are entered or pasted on up to
six 96-well plates (blanks, standards and samples in any combination,
each plate with its own blank wells; one calibration curve per plate of
standards), with a table of dilution factors and sample volumes. The
plate reader export is imported. A calibration curve or per-well kinetic
regressions are calculated, with blank corrections. Results are given
per technical replicate, with quality flags (R² threshold, values
outside the calibration range), optional removal of wells with an undo
history, and means per sample. Results are then normalized to the
protein concentrations (except in the Proteins module), using either the
Proteins module of the same session or a protein file. Finally, a
multi-sheet Excel workbook records every intermediate table and all
analysis parameters.

The Univariate tests module follows the conventional approach
(assumption tests, global test and pairwise comparisons): the test is
chosen based on the normality of the residuals and the homogeneity of
the variances, and potential outliers are listed (Tukey’s rule) but
never removed automatically.

The Statistical models module compares experimental groups for each
variable with a pre-specified strategy that follows the current
recommendations for ecotoxicity data (Daniels et al., 2026; Moe et al.,
2025). The strategy includes: Group as fixed effect and Tank as random
effect when individuals were kept in tanks (Hurlbert, 1984); Gamma
distribution with log link by default, without transformation of the
data; distribution checked with randomized quantile residuals before any
treatment p-value is shown; Wald tests with degrees of freedom at the
level of the experimental units; effect sizes as % change with
confidence intervals, R² and ICC (Nakagawa et al., 2017); optional
permutation test of whole tanks (robustness check, off by default);
flagging of potential outliers with documented removal and sensitivity
analysis; test of changes in inter-individual variability (Szabó et al.,
2021). The rationale of every step is explained in plain language in the
“00. Statistical strategy” tab.

The Multivariate analyses module explores several variables measured on
the same individuals (PCA on z-scores, correlation matrix and heatmap
with hierarchical clustering, PERMANOVA with PERMDISP). It also
integrates them into one index per group. With a reference group, it
uses an adaptation of the IBR-T (Integrative Biomarker Response –
Threshold; Catteau et al., 2023; based on the IBRv2 of Sanchez et al.,
2013). This index integrates the variables that differ significantly
from the reference group (Univariate tests or Statistical models)
instead of using thresholds. Without a reference group, it uses the
original IBR (Integrated Biomarker Response; Beliaeff and Burgeot, 2002;
with IBR/n of Broeg and Lehtonen, 2006).

Every graph can be edited in the application (texts, colors, theme,
axes) and downloaded as PNG, TIFF (150 to 600 DPI), SVG or PDF; the
graphs of several variables can be combined into a multi-panel figure.

The CAT activity module has no plate layout: each cuvette gives one
kinetic run, imported either as a folder of files (one spectrophotometer
export per sample, named after the measurement) or as a single file with
one column per measurement. A measurement table gives the SampleID
(`Blank` for the blank), the volume of extract (5 µL by default, in a
final volume of 500 µL) and the dilution factor of each measurement.

## Analysis in R scripts

Each module can also be run from R, with the same functions as the
application:
[`beatox_proteins()`](https://colleenguinle.github.io/BEATOX/reference/beatox_proteins.md),
[`beatox_catalase()`](https://colleenguinle.github.io/BEATOX/reference/beatox_catalase.md),
[`beatox_sod()`](https://colleenguinle.github.io/BEATOX/reference/beatox_sod.md),
[`beatox_gst()`](https://colleenguinle.github.io/BEATOX/reference/beatox_gst.md),
[`beatox_ache()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ache.md),
[`beatox_looh()`](https://colleenguinle.github.io/BEATOX/reference/beatox_looh.md),
[`beatox_univariate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_univariate.md),
[`beatox_stats()`](https://colleenguinle.github.io/BEATOX/reference/beatox_stats.md),
[`beatox_multivariate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_multivariate.md)
and
[`beatox_ibrt()`](https://colleenguinle.github.io/BEATOX/reference/beatox_ibrt.md),
and
[`beatox_plate()`](https://colleenguinle.github.io/BEATOX/reference/beatox_plate.md)
to write plate layouts. The **R code** module of the application writes
the script of the analysis done in the application (files, plate
layouts, sample tables, parameters, removed wells and values). Running
it gives the same results, and the script documents every step of the
analysis.

## Installation on a computer without internet access

To use BEATOX on a computer without internet access, build the package
once on a connected computer (`devtools::build()` in the BEATOX project,
or `R CMD build BEATOX`), copy the file obtained (`BEATOX_1.0.0.tar.gz`)
with the binaries of its dependencies, and install it with
`install.packages("BEATOX_1.0.0.tar.gz", repos = NULL)`.

## Example data

[`beatox_example()`](https://colleenguinle.github.io/BEATOX/reference/beatox_example.md)
(or the **Load example data** button) opens the application in example
mode, clearly identified by a banner, with a fictitious dataset already
loaded in every module: plate layouts (validated), dilution factors and
volumes, and plate reader files (imported). The user only runs the
calculation steps.

The dataset is simulated for demonstration purposes. It reproduces a
28-day laboratory exposure of blue mussels (*Mytilus edulis*) to
trifluoroacetic acid (TFA) at 1 µg/L (Low TFA) and 100 µg/L (High TFA),
compared with a control. There are three replicate tanks of eight
mussels per condition (72 individuals, samples named
`T<tank>-I<individual>`). The samples are the cytosolic fraction of
digestive gland extracts, each measured in triplicate wells, so the 72
samples fill three plates per assay (each plate holds one tank of each
condition). Protein concentrations (about 1.5–2 mg/mL), enzyme
activities, inter-individual variability, calibration curves and
kinetics (first readings out of the linear range, slight slowing down of
the reactions) mimic real mussel data. Abnormal values are included on
purpose to show how they are handled: a well outside the calibration
range (Proteins), an air bubble (AChE), a well without extract (GST),
three catalase measurements (a cuvette mixed too late, an initial
absorbance above the range of the protocol, an extract measured with two
volumes) and an extract with an abnormally high value (LOOH). They are
listed in `README_example_data.txt`. The table of the Statistical models
module contains the values obtained by processing these plates with the
application. The data are generated from known true values, given in the
sheet “True values (simulation)” of the example layouts file. The tests
check that the application recovers them within a tolerance (internal
consistency of the calculations, not a comparison with other software).

The example files can also be imported manually:

``` r

beatox_example_file()                           # list of the example files
beatox_example_file("Statistics_example.csv")   # path to one file
```

## Input formats

Every import accepts `.csv`, `.txt`, `.xlsx` and `.xls` files.

**Plate reader exports.** The exports of the Thermo Scientific Varioskan
LUX are read directly: end-point readings (Proteins, LOOH) from a table
whose column headers contain the well coordinates, e.g., `Abs (A01)`, or
from a 96-well plate matrix (rows A–H, columns 1–12); kinetic readings
(SOD, GST, AChE) from a table with a time column `avg. time [s]` and one
column per well. For the exports of **other plate readers**, use the
generic formats:

- kinetic readings: a time column whose header starts with `Time`
  (`Time (s)`, `Time (min)`; values in seconds unless the header says
  `min`, or `h:mm:ss`) and one column per well named `A01` or `A1`;
- end-point readings: a plate matrix (column numbers 1–12 in the first
  row, row letters A–H in the first column), or one column per well.

Templates:
[`beatox_template_file()`](https://colleenguinle.github.io/BEATOX/reference/beatox_template_file.md)
(also downloadable from the Home page of the application). The sheet and
the header row are detected automatically; wells of the file that are
not in the plate layout are ignored.

**Spectrophotometer kinetics (Catalase).** One file per measurement (the
name of the file is the name of the measurement), or one file with a
time column (`Time/s`) and one absorbance column per measurement, with
the measurement names in the row above the header. Template:
`beatox_template_file("Template_kinetic_cuvette.xlsx")`.

**Plate layouts.** `Blank` for blank wells (`Blank1` with
mercaptoethanol and `Blank2` without mercaptoethanol for SOD),
`Std<concentration>` for the standards (e.g., `Std0.2` mg/mL BSA,
`Std800` µM TBH, `Std10` U/mL SOD standard), and any name for the
samples. Replicate wells of the same sample share the same name.

**Statistical data table (.csv, .txt, .xlsx, .xls).** One row per
individual, with the columns `Sample`, `Group` (or `Groupe`, `Condition`
or `Site`), `Tank` (optional) and one column per variable (any numeric
data: biomarkers, physico-chemical parameters, morphometry…). Columns
can be in any order; decimal commas and points are both accepted.

## Units of the results

| Module | Result per volume of extract | Result normalized to protein content |
|----|----|----|
| Proteins | Protein concentration (mg/mL) | – |
| CAT activity | CAT activity (U/mL); 1 U = 1 µmol H₂O₂ decomposed/min | CAT specific activity (U/mg protein) |
| SOD activity | SOD activity (U/mL); 1 U/mL = activity of an extract that, loaded at the volume of the standards, inhibits the rate of NADH oxidation by 50% under the assay conditions | SOD specific activity (U/mg protein) |
| GST activity | GST activity (nmol GS-DNB/min/mL) | GST specific activity (nmol GS-DNB/min/mg protein) |
| AChE activity | AChE activity (nmol ASCh hydrolyzed/min/mL) | AChE specific activity (nmol ASCh hydrolyzed/min/mg protein) |
| LOOH | TBH equivalents (µM) | LOOH (nmol TBH/mg protein) |

Default assay constants (the extinction coefficients can be changed in
the application when the protocol differs): CAT, ε(H₂O₂, 240 nm) = 43.6
M⁻¹ cm⁻¹; GST, ε(GS-DNB, 340 nm) = 9.6 mM⁻¹ cm⁻¹; AChE, ε(TNB, 412 nm) =
13.6 mM⁻¹ cm⁻¹ (Ellman et al., 1961; with a reading at 405 nm, the
activities are slightly underestimated); SOD, NADH oxidation followed at
340 nm; LOOH, xylenol orange complex read near its absorption maximum
(560–580 nm; 570 nm in Arab and Steghens, 2004) or, as in the protocol
used to develop the module, at 620 nm. LOOH results are in TBH
equivalents (calibration curve, no extinction coefficient), so the
standards and the samples only need to be read at the same wavelength.

## Validation

The calculations are covered by unit tests (`tests/testthat/`) that run
the complete workflow of every module on the simulated example data and
check that the values used to simulate the data (protein concentrations,
enzyme activities, LOOH concentrations) are recovered. Other tests check
the parsing of dilution factors, plate layouts and data tables, and the
statistical models (univariate tests are compared with the reference
implementations of R, e.g.,
[`TukeyHSD()`](https://rdrr.io/r/stats/TukeyHSD.html) and
[`prcomp()`](https://rdrr.io/r/stats/prcomp.html)). The tests and
`R CMD check` run automatically after each code change (GitHub Actions).

``` r

devtools::test()
```

## Versions

BEATOX follows [semantic versioning](https://semver.org/)
(MAJOR.MINOR.PATCH):

- **MAJOR**: a change in the way results are calculated (results
  obtained with an earlier version may differ);
- **MINOR**: new features that do not change the calculations;
- **PATCH**: bug fixes.

The version used for an analysis is recorded in the Excel exports and in
the R script of the R code module. The changes of each version are
listed in the NEWS file of the package (`news(package = "BEATOX")`).

## References

- Anderson MJ (2001) Austral Ecol 26:32–46.
  <https://doi.org/10.1111/j.1442-9993.2001.01070.pp.x>
- Anderson MJ (2006) Biometrics 62:245–253.
  <https://doi.org/10.1111/j.1541-0420.2005.00440.x>
- Arab K, Steghens JP (2004) Anal Biochem 325:158–163.
  <https://doi.org/10.1016/j.ab.2003.10.022>
- Beliaeff B, Burgeot T (2002) Environ Toxicol Chem 21:1316–1322.
  <https://doi.org/10.1002/etc.5620210629>
- Bradford MM (1976) Anal Biochem 72:248–254.
  <https://doi.org/10.1016/0003-2697(76)90527-3>
- Broeg K, Lehtonen KK (2006) Mar Pollut Bull 53:508–522.
  <https://doi.org/10.1016/j.marpolbul.2006.02.004>
- Brooks ME et al. (2017) R J 9:378–400.
  <https://doi.org/10.32614/RJ-2017-066>
- Catteau A et al. (2023) J Environ Manage 341:118049.
  <https://doi.org/10.1016/j.jenvman.2023.118049>
- Claiborne A (1985) Catalase activity. In: Greenwald RA (ed) CRC
  Handbook of Methods for Oxygen Radical Research. CRC Press, Boca
  Raton, pp 283–284.
- Daniels B et al. (2026) Integr Environ Assess Manag 22:706–716.
  <https://doi.org/10.1093/inteam/vjaf113>
- Ellman GL et al. (1961) Biochem Pharmacol 7:88–95.
  <https://doi.org/10.1016/0006-2952(61)90145-9>
- Habig WH et al. (1974) J Biol Chem 249:7130–7139.
  <https://doi.org/10.1016/S0021-9258(19)42083-8>
- Hurlbert SH (1984) Ecol Monogr 54:187–211.
  <https://doi.org/10.2307/1942661>
- Moe SJ et al. (2025) Integr Environ Assess Manag 21:475–476.
  <https://doi.org/10.1093/inteam/vjaf029>
- Nakagawa S et al. (2017) J R Soc Interface 14:20170213.
  <https://doi.org/10.1098/rsif.2017.0213>
- Noury P (2016) Dosage de l’activité enzymatique Super Oxyde Dismutase
  (SOD) sur microplaque (in French).
  <https://hal.inrae.fr/hal-02602440v1>
- Paoletti F et al. (1986) Anal Biochem 154:536–541.
  <https://doi.org/10.1016/0003-2697(86)90026-6>
- Sanchez W et al. (2013) Environ Sci Pollut Res 20:2721–2725.
  <https://doi.org/10.1007/s11356-012-1359-1>
- Szabó B et al. (2021) Ecotoxicol Environ Saf 217:112260.
  <https://doi.org/10.1016/j.ecoenv.2021.112260>
