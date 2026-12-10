# Multivariate analyses of a data table

Runs the analyses of the Multivariate analyses module on a data table
(one row per individual: `Sample`, `Group` (or `Groupe`, `Condition` or
`Site`), optional `Tank`, and numeric variables): PCA, correlations,
values of the heatmap, PERMANOVA with PERMDISP, and the integrated
index: IBR-T (Catteau et al., 2023) when a reference group is given,
original IBR (Beliaeff and Burgeot, 2002) otherwise.

## Usage

``` r
beatox_multivariate(
  data_file,
  variables = NULL,
  positive_only = TRUE,
  missing = c("median", "mean", "complete"),
  log = FALSE,
  reference = NULL,
  source = c("univariate", "models"),
  alpha = 0.05,
  permutations = 999,
  comparisons = c("all", "reference"),
  cor_method = c("spearman", "pearson"),
  inhibited = NULL
)
```

## Arguments

- data_file:

  Path of the data table (`.csv`, `.txt`, `.xlsx`, `.xls`).

- variables:

  Variables analyzed (all the numeric columns by default).

- positive_only:

  Replace the negative or zero values by NA.

- missing:

  Missing values replaced by the `"median"` or the `"mean"` of the
  variable, or individuals with a missing value removed (`"complete"`);
  PCA, heatmap and PERMANOVA (z-scores of the variables).

- log:

  Log10 transformation of the variables before the z-scores (PCA,
  heatmap, PERMANOVA).

- reference:

  Reference group of the IBR-T index (`NULL`: original IBR).

- source:

  Significance of the differences with the reference: `"univariate"`
  (univariate tests) or `"models"` (statistical models).

- alpha:

  Significance threshold.

- permutations:

  Number of permutations of the PERMANOVA.

- comparisons:

  Pairwise PERMANOVA: `"all"` or `"reference"`.

- cor_method:

  `"spearman"` or `"pearson"`.

- inhibited:

  Original IBR: variables whose biological effect is an inhibition
  (e.g., `"AChE"`): their standardized values are reversed (Z = -Y;
  Beliaeff and Burgeot, 2002).

## Value

A list: `data`, `pca`, `correlations`, `heatmap` (group means of the
z-scores), `permanova` and `index`.
