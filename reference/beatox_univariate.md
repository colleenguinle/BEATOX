# Univariate tests of groups

Runs the analysis of the Univariate tests module for every variable of a
data table (one row per individual, columns `Sample`, `Group` (or
`Groupe`, `Condition` or `Site`), optional `Tank` (not used), one column
per variable): Shapiro-Wilk test on the residuals of the one-way model,
Levene test (centered on the medians), potential outliers (Tukey's
rule), global test (Student / Welch t-test or Wilcoxon-Mann-Whitney test
for 2 groups; one-way ANOVA, Welch ANOVA or Kruskal-Wallis test
otherwise), pairwise comparisons (Tukey HSD, Dunnett, Games-Howell or
Dunn test) and letters / stars of the graphs.

## Usage

``` r
beatox_univariate(
  data_file,
  alpha = UNI_DEFAULT_ALPHA,
  comparisons = c("all", "reference"),
  reference = NULL,
  p_adjust = c("holm", "BH", "bonferroni"),
  test = c("auto", "parametric", "nonparametric"),
  protected = TRUE,
  letter_order = c("mean", "groups"),
  exclusions = NULL
)
```

## Arguments

- data_file:

  Path of the data table (`.csv`, `.txt`, `.xlsx`, `.xls`).

- alpha:

  Significance threshold.

- comparisons:

  `"all"` (all pairs) or `"reference"` (each group vs the reference).

- reference:

  Reference group (first group by default).

- p_adjust:

  Correction of the p-values of the pairwise comparisons (`"holm"`,
  `"BH"` or `"bonferroni"`; the Tukey HSD test includes its own
  correction).

- test:

  `"auto"` (choice from the assumption tests), `"parametric"` or
  `"nonparametric"`.

- protected:

  Pairwise differences shown (letters, stars) only when the global test
  is significant.

- letter_order:

  Order of the letters: `"mean"` (groups ranked by decreasing mean, the
  highest group gets "a") or `"groups"` (the first group gets "a").

- exclusions:

  Data frame of the values removed from the analysis of one variable
  (the other variables of the individual are kept), with the columns
  `Sample` and `Variable` (and optionally `Row_ID`, the row of the
  individual in the table, used when Sample names are duplicated).

## Value

A list: `results` (one list per variable), `summary`, `descriptive`,
`normality_residuals` (test used for the decision), `normality`
(Shapiro-Wilk in each group, description only), `outliers`,
`homogeneity`, `global`, `pairwise` and `annotations` (data frames
gathering all variables).
